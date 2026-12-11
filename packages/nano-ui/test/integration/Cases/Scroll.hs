{-# OPTIONS_GHC -O0 #-}
module Cases.Scroll (tests) where

import Spec
import Data.List (sort)
import Data.Maybe (isJust)
import Data.Text qualified as T
import NanoUI.Internal.Context (ctxNodeArena, setDrawSnapScale)
import NanoUI.Internal.Layout.Arena
  ( findNodeM
  , getNodeValue
  , getNodeType
  , getNodeRect
  , getScrollContentW
  , getWidgetId
  )
import NanoUI.Testing.Sim

tests :: [Spec]
tests =
  [ spec "scroll-thumb" runScrollThumbTest
  , pixelSpec "scroll-bar-gutter" runScrollBarGutterTest
  , spec "scroll-bar-short-track" runScrollBarShortTrackTest
  , spec "scroll-damage" runScrollDamageTest
  , spec "page-backdrop" runPageBackdropTest
  , spec "scroll-tall-label-cull" runTallLabelCullTest
  , spec "nested-scroll" runNestedScrollTest
  , spec "scroll-hit" runScrollHitTest
  , spec "scroll-disjoint-viewport" runDisjointViewportTest
  , spec "scroll-lockstep-probe" runScrollLockstepProbeTest
  , spec "scroll-2d-layout" runScroll2DLayoutTest
  , pixelSpec "scroll-wheel-tuning" runScrollTuningTest
  , pixelSpec "scroll-commands" runScrollCommandsTest
  , spec "scroll-wheel-routing" runWheelRoutingTest
  , spec "scroll-grow-and-overlay" runScrollGrowOverlayTest
  , spec "scroll-focusable-list-nav" runScrollFocusableListNavTest
  ]

-- | Labels @prefix 1@ to @prefix n@.
numbered :: String -> Int -> NanoUI ()
numbered prefix n = mapM_ (\i -> label (T.pack (prefix <> show i))) [1 .. n]

-- | The thumb shows a grab cursor and, pressed, a grabbing one, and neither
-- behind a modal. Hovered or dragged anywhere it brightens; moving onto or
-- off the bar wakes a frame repainting the bar alone, moving along it none.
runScrollThumbTest :: Context -> IORef Int -> IO ()
runScrollThumbTest ctx failed = do
  dialog <- newVar False
  let off = withInputOff 200 120
      eightLines = scrollArea (fillW . fixedH 80) (column (replicateM_ 8 (label "scroll line")))
      ui = eightLines <* modal dialog "Title" (label "body")
  (sid, ()) <- warmup2 ctx off ui
  theme <- readIORef (ctxTheme ctx)
  let rest = scrollBarThumbColor (themeInput theme) theme
      hovered = scrollBarThumbHoverColor (themeInput theme) theme
      thumbIs inp want = do
        (_, dd, _) <- runFrame ctx inp ui
        colors <- map snd <$> drawQuads dd
        assert failed (want `elem` colors && notElem (if want == rest then hovered else rest) colors)
  assertJustM failed (getPrevRect ctx sid) $ \(Rect rx ry rw rh) -> do
    let thumbX = rx + rw - scrollBarGutter ScrollBarList 0 / 2
        onBar y = off {inputMousePos = V2 thumbX y}
        over = onBar (ry + rh / 2)
    assert failed =<< needsRedraw ctx off over
    thumbIs over hovered
    damage <- takeDamage ctx
    assert failed (case damage of DamageClip r -> rectW r < 30; DamageFull -> False)
    assert failed . not =<< needsRedraw ctx over (onBar (ry + rh / 2 + 4))
    assert failed =<< needsRedraw ctx over off
    thumbIs off rest
    thumbIs (applyMouseButton MouseLeft True over) hovered
    thumbIs (holdAt off (V2 20 (ry + rh / 2))) hovered
    thumbIs (applyMouseButton MouseLeft False off) rest
    assertJustM failed (findGrabHover ctx ui off thumbX [ry + rh * n / 8 | n <- [1 .. 7]]) $ \hover -> do
      let down = applyMouseButton MouseLeft True hover
      _ <- runFrame ctx down ui
      assert failed =<< cursorKindIs ctx down UiCursorGrabbing
      _ <- runFrame ctx (releaseAt down) ui
      writeVarIO dialog True
      assertEq failed UiCursorDefault =<< cursorOver ctx hover ui (inputMousePos hover)

-- | Content stops one gap (the right padding, at least the side gap) before
-- the bar's gutter. A list bar keeps that gap to its well's edge; a page bar
-- sits a side gap inside the page's edge, where it alone takes the pointer.
runScrollBarGutterTest :: Context -> IORef Int -> IO ()
runScrollBarGutterTest ctx failed = do
  let listPad = padR (layoutPadding defaultLayout)
      wideThen n = labelWith' fillW "Wide" <* replicateM_ n (label "scroll line")
      page = scrollArea (padAll 12 . grow) (wideThen 20)
      grown = scrollArea (tight . grow) (wideThen 20)
      listBar = scrollBarGutter ScrollBarList
  forM_
    [ (withInput 200 120, scrollArea (fillW . fixedH 60) (wideThen 8), listBar listPad, listPad)
    , (withInput 240 140, grown, scrollBarGutter ScrollBarPage 0, 0)
    , (withInput 240 140, page, scrollBarGutter ScrollBarPage 12, 12)
    , (withInput 240 140, panelWith grow grown, listBar 0, 0)
    ]
    $ \(inp0, ui, gutter, endPad) -> do
      (sid, child) <- warmup2 ctx inp0 ui
      assertScrollGutterPad failed ctx sid child gutter endPad
  let inp0 = withInputOff 240 140
  (sid, _) <- warmup2 ctx inp0 page
  assertJustM failed (getPrevRect ctx sid) $ \(Rect sx sy sw sh) -> do
    let barLeft = sx + sw - scrollBarGutter ScrollBarPage 12
        grabs x = isJust <$> findGrabHover ctx page inp0 x [sy + sh * n / 8 | n <- [1 .. 7]]
    hits <- mapM grabs [barLeft + scrollBarWidth / 2, sx + sw - 1, barLeft - 6]
    assertEq failed [True, False, False] hits

-- | A track shorter than the smallest thumb shows no bar, rather than a
-- thumb that overruns it and moves against the offset.
runScrollBarShortTrackTest :: Context -> IORef Int -> IO ()
runScrollBarShortTrackTest _ failed = do
  let bar h = scrollBarLayout ScrollBarList DirColumn 0 0 100 h (Padding 0 0 0 0) 500
  assert failed (not (isJust (bar 20 0)))
  -- A track as long as the smallest thumb still shows one.
  assertJust failed (bar 22 100) $ \layout -> assert failed (covers (sbTrack layout) (sbThumb layout))

-- | A scroll damages the viewport only. A text edit repaints the bar's lane
-- only when the content's size changes. A hover in a page scroller damages
-- within the window.
runScrollDamageTest :: Context -> IORef Int -> IO ()
runScrollDamageTest ctx failed = do
  let inp0 = withInputOff 200 120
      linesOf :: T.Text -> T.Text -> NanoUI WidgetId
      linesOf firstLine lastLine = fmap fst . scrollArea (fillW . fixedH 60) . column $ do
        label firstLine
        replicateM_ 6 (label "scroll line")
        label lastLine
      clipOf c = takeDamage c >>= \case
        DamageClip r -> pure (Just r)
        DamageFull -> pure Nothing
      painted r = rectW r > 0 && rectH r > 0
      ui = linesOf "count 1" "last"
  sid <- warmup2 ctx inp0 ui
  forM_ [24, 48] $ \off -> do
    _ <- runFrame ctx inp0 (ui <* liftIO (setScrollOffsetIO ctx sid off))
    assertJustM failed (clipOf ctx) $ \r -> assert failed (painted r && rectH r <= 60 + defaultDamageSlop * 2)
  setScrollOffsetIO ctx sid 0
  _ <- warmup2 ctx inp0 ui
  assertJustM failed (getPrevRect ctx sid) $ \(Rect sx sy sw sh) -> do
    _ <- runFrame ctx inp0 (linesOf "count 2" "last")
    let lane = V2 (sx + sw - 2) (sy + sh / 2)
    assertJustM failed (clipOf ctx) $ \r -> assert failed (painted r && not (rectContains r lane))
  -- On the page the lines that move repaint the window whole, so make the
  -- content taller in a floating window, which clips them to its viewport.
  let inWindow lastLine = snd <$> floatingWindow' (constVar True) "Lines" (linesOf "count 1" lastLine)
      winInp = withInputOff 640 400
  mWsid <- warmup2 ctx winInp (inWindow "last")
  assertJust failed mWsid $ \wsid -> assertJustM failed (getPrevRect ctx wsid) $ \(Rect wx wy ww wh) -> do
    _ <- runFrame ctx winInp (inWindow "last\nmore\nmore")
    assertJustM failed (clipOf ctx) $ \r -> assert failed (rectContains r (V2 (wx + ww - 2) (wy + wh / 2)))
  pixel <- newPixelContext
  let controls = scrollWith (tight . grow) . columnWith (padAll 8 . gap 8 . fillW) . card $ do
        heading "Controls"
        (cb, _) <- withValue False (checkbox' "Feature")
        void (withValue 50 (slider 0 100))
        numbered "pad line " 16
        pure cb
  runSim pixel failed (withInputOff 400 160) controls $ do
    _ <- moveTo . On =<< result
    dmg <- frameDamage
    check (case dmg of DamageFull -> True; DamageClip (Rect _ y _ h) -> y >= -1 && y + h <= 161)

-- | A page-level scroller paints no well, so every clip frame fills its
-- viewport, or the strip scrolled content vacates shows a ghost. A full
-- frame leaves the page surface to the backend clear ('pageColor' or
-- 'panelPage' if set), and the scroller's backdrop only over something drawn
-- under it.
runPageBackdropTest :: Context -> IORef Int -> IO ()
runPageBackdropTest ctx failed = do
  theme <- readIORef (ctxTheme ctx)
  let inp0 = withInputOff 300 220
      page around = fmap fst . around $ scrollArea grow (column (replicateM_ 20 (label "backdrop line")))
      near a b = abs (a - b) <= 0.6
      sameViewport (Rect rx ry rw rh) (Rect qx qy qw qh) =
        near qx rx && near qy ry && near (qx + qw) (rx + rw) && near (qy + qh) (ry + rh)
      -- The frame after @prep@ on a fresh context: its clear colour, and
      -- how many quads fill the scroller's viewport.
      frameAfter full ui prep = do
        c <- newContext
        writeIORef (ctxPaintFull c) full
        sid <- warmup2 c inp0 ui
        void (prep c sid)
        (_, draw, _) <- runFrame c inp0 ui
        quads <- drawQuads draw
        Just r <- getPrevRect c sid
        pure (drawClear draw, length [() | (q, _) <- quads, sameViewport r q])
      red = colorRGBA 1 2 3 255
      -- A clip frame after a scroll that repaints a few lines (a frame with
      -- nothing damaged paints nothing).
      scrolled c sid = do
        setScrollOffsetIO c sid 120
        _ <- runFrame c inp0 (page id)
        damageRect c (Rect 10 10 20 20)
  (_, fills) <- frameAfter False (page id) scrolled
  assertGt failed fills 0
  forM_
    [ (id, themeWindow theme, 0)
    , (themed (pageColor red theme), red, 0)
    , (themed (panelPage theme), styleBg (themePanel theme), 0)
    , (panel, themeWindow theme, 1)
    ]
    $ \(around, bg, n) -> assertEq failed (bg, n) =<< frameAfter True (page around) (\_ _ -> pure ())

-- | A label far taller than its scroller draws only the lines near the
-- viewport, wherever it is scrolled, yet every row of the viewport shows a
-- glyph (monospace glyphs are boxes a line tall).
runTallLabelCullTest :: Context -> IORef Int -> IO ()
runTallLabelCullTest ctx failed = do
  let inp0 = withInputOff 300 220
      txt = T.intercalate "\n" [T.pack ("line " <> show i) | i <- [1 .. 1000 :: Int]]
      ui = fmap fst $ scrollArea (fillW . fixedH 100) (labelWith fillW txt)
  sid <- warmup2 ctx inp0 ui
  forM_ [0, 3333, 1000000] $ \off -> do
    setScrollOffsetIO ctx sid off
    (_, draw, _) <- run2Frames ctx inp0 ui
    assertJustM failed (getPrevRect ctx sid) $ \(Rect rx ry rw rh) -> do
      quads <- drawQuads draw
      -- Glyph boxes, not the scroller's backdrop, border or bar.
      let glyphs = [r | (r@(Rect qx _ qw qh), _) <- quads, qw < 40, qh < 40, qx < rx + rw / 2]
          shown y = any (\(Rect _ gy _ gh) -> gy <= y && y < gy + gh) glyphs
      assert failed (length quads < 400)
      assert failed (all shown [ry + fromIntegral k | k <- [12, 17 .. floor rh - 12 :: Int]])

-- | The wheel goes to the scroller under the pointer, not the focused one:
-- the inner of two nested ones, the outer once the inner is at its end, and
-- by where they are drawn (not above the scrolled inner viewport). An inner
-- scroller clipped out below the outer viewport takes none.
runNestedScrollTest :: Context -> IORef Int -> IO ()
runNestedScrollTest ctx failed = do
  let ui = scrollArea (fillW . fixedH 90) . column $ do
        (inner, _) <- scrollArea (fillW . fixedH 40) . column $ button' "In" >> numbered "in " 12
        numbered "out " 12
        pure inner
  runSim ctx failed (withInput 240 220) ui $ do
    (outer, inner) <- result
    let offsets = (,) <$> scrollOffsetOf outer <*> scrollOffsetOf inner
        notch = frameWith (\i -> i {inputScroll = V2 0 1})
        pump prev = do
          (_, now) <- notch >> offsets
          when (now > prev) (pump now)
    r@(Rect ix iy iw ih) <- prevRect inner
    Rect _ oy _ oh <- prevRect outer
    pressTab 1
    check . (/= WidgetId 0) =<< focusedId
    _ <- wheel (at 230 210) (V2 0 1)
    checkEq (0, 0) =<< offsets
    _ <- wheel (Within r) (V2 0 1)
    (o1, i1) <- offsets
    checkEq 0 o1
    checkGt i1 0
    pump i1
    (o2, iMax) <- offsets
    checkEq 0 o2
    _ <- wheel (at (ix + iw / 2) (iy - 6)) (V2 0 (-1))
    checkEq iMax . snd =<< offsets
    _ <- wheel (at (ix + iw / 2) (min (oy + oh - 4) (iy + ih + 8))) (V2 0 1)
    o3 <- fst <$> offsets
    checkGt o3 0
  c <- newContext
  let below = scrollArea (fillW . fixedH 80) . column $ do
        numbered "out " 10
        fst <$> scrollArea (fillW . fixedH 36) (column (numbered "in " 8))
  runSim c failed (withInput 200 400) below $ do
    (_, inner) <- result
    r <- prevRect inner
    check (v2Y (spanCenter r) > 80 && v2Y (spanCenter r) < 400)
    _ <- wheel (Within r) (V2 0 1)
    checkEq 0 =<< scrollOffsetOf inner

-- | A button scrolled into view, in a fixed or a page-level scroller, takes
-- the click where it is drawn. One scrolled out keeps its last rect, but a
-- pointer there neither hovers it, shows its cursor nor clicks it.
runScrollHitTest :: Context -> IORef Int -> IO ()
runScrollHitTest _ failed = do
  let target layout pads = do
        hitVar <- useVar ("" :: T.Text)
        hit <- readVar hitVar
        (sid, btn) <- scrollArea layout . column $ do
          replicateM_ pads (label "pad")
          b <- button' "Target"
          when (respClicked b) (writeVar hitVar "yes")
          pure b
        pure (sid, btn, hit)
      wheelDown n = do
        (sid, _, _) <- result
        replicateM_ n (wheel (OnWidget sid) (V2 0 1))
        scrollOffsetOf sid
      hitOf (_, _, hit) = hit
  let hosts =
        [(newContext, withInput 240 160, fillW . fixedH 80), (newPixelContext, withInput 640 120, tight . grow)]
  forM_ hosts $
    \(mk, inp, layout) -> do
      ctx <- mk
      runSim ctx failed inp (target layout 6) $ do
        off <- wheelDown 8
        checkGt off 0
        (_, b, _) <- frame
        checkEq "yes" . hitOf =<< click (On b)
  ctx <- newContext
  runSim ctx failed (withInput 240 160) (target (fillW . fixedH 8) 40) $ do
    _ <- wheelDown 80
    (_, b, _) <- result
    r <- prevRect (respId b)
    checkEq UiCursorDefault =<< cursorAt (Within r)
    check . (/= respId b) =<< hotId
    checkEq "" . hitOf =<< click (Within r)

-- | Content of a scroller outside its parent's viewport has an empty clip
-- (rather than none, which would draw it) and takes no pointer input, even scrolled up into the
-- outer viewport's rect. In view, a pinned button wins over layered ones,
-- and the top layer's button wins beside it.
runDisjointViewportTest :: Context -> IORef Int -> IO ()
runDisjointViewportTest ctx failed = do
  let filler h = spacer (Fixed 10) (Fixed h)
      ui = fmap (\(outer, (inner, bs)) -> (outer, inner, bs)) . scrollArea (fixedH 100 . fillW) . column $ do
        filler 150
        inner <- scrollArea (fixedH 30 . fillW) . column $ do
          stacked <- layers (mapM (buttonWith' (fixedWH 100 20)) ["Under", "Over"])
          pinned <- buttonWith' (pinAt 60 0 . fixedWH 40 20) "Pin"
          filler 200
          pure (stacked ++ [pinned])
        filler 100
        pure inner
      -- A point on the top layer's button left of the pinned one, and on the pinned one.
      targets bs =
        let V2 _ y = centerOf (bs !! 1)
         in [(1, V2 (rectX (respRect (bs !! 1)) + 10) y), (2 :: Int, centerOf (bs !! 2))]
      buttonsAfter offsets = liftIO offsets >> (\(_, _, bs) -> bs) <$> settle
      hotAt p = moveTo (At p) >> frame >> hotId
  runSim ctx failed (withInputOff 300 200) ui $ do
    (outer, inner, _) <- result
    hidden <- buttonsAfter (setScrollOffsetIO ctx inner 100)
    mapM_ expectNot ["Under", "Over", "Pin"]
    forM_ (targets hidden) $ \(_, p) -> do
      check (v2Y p > 0 && v2Y p < 100)
      check . (`notElem` map respId hidden) =<< hotAt p
      (_, _, pressed) <- press (At p)
      check (not (any (\r -> respHovered r || respPressed r) pressed))
      (_, _, clicked) <- release
      check (not (any respClicked clicked))
    shown <- buttonsAfter (setScrollOffsetIO ctx inner 0 >> setScrollOffsetIO ctx outer 140)
    forM_ (targets shown) $ \(i, p) -> do
      checkEq (respId (shown !! i)) =<< hotAt p
      (_, _, clicked) <- click (At p)
      checkEq [j == i | j <- [0 .. 2]] (map respClicked clicked)

-- | Probe for the reported scroll stair-stepping: at a display scale of 2,
-- through fractional offsets, each row's text and the separators beside it
-- move by the same delta in the final (snapped) vertex buffer.
runScrollLockstepProbeTest :: Context -> IORef Int -> IO ()
runScrollLockstepProbeTest ctx failed = do
  setDrawSnapScale ctx 2
  let inp0 = withInput 300 220
      rows =
        [ ("Feature", "Enabled")
        , ("Volume", "50")
        , ("Quality", "High")
        , ("Accent", "#3D7EFF")
        , ("Theme", "Tomorrow at Midnight Min")
        , ("Theme radio", "Theme radio value")
        , ("Name", "Ada Lovelace")
        , ("Notes", "short note")
        , ("Tree", "1 visible item")
        , ("Table sort", "Name")
        ]
      kvRow k v = rowWith (tight . gap 12 . alignMiddle . fillW) $ do
        labelWith (minW 88 . tight) k
        labelWith (tight . fillW . alignEnd) v
      ui = scrollArea (fillW . fixedH 200) (column (mapM_ (\(k, v) -> kvRow k v >> separator) rows))
  (sid, ()) <- warmup2 ctx inp0 ui
  yss <- forM [0.0, 0.3, 0.6, 1.0, 1.3, 1.7, 2.0, 2.4, 2.7, 3.1, 3.4, 3.8] $ \off -> do
    setScrollOffsetIO ctx sid off
    (_, draw, _) <- run2Frames ctx inp0 ui
    ss <- collectTextSpans ctx
    vs <- drawnVertices draw
    -- Solid fills sample the atlas's white texel (a copy of
    -- 'NanoUI.Internal.Draw.Arena.whitePixel', which tests cannot import).
    let white = 1.5 / 1024
        solid u v = abs (u - white) < 1.0e-6 && abs (v - white) < 1.0e-6
        keyYs = [y | (k, _) <- rows, y <- take 1 (spanYOf k ss)]
        -- The buffer holds each quad as four vertices.
        quads (a : b : c : d : rest) = [a, b, c, d] : quads rest
        quads _ = []
        fills =
          [ (minimum (map vY q), maximum xs - minimum xs)
          | q@(v : _) <- quads vs
          , solid (vU v) (vV v)
          , let xs = map vX q
          ]
    pure (sort keyYs, sort [y1 | (y1, w) <- fills, w > 60, y1 > 1])
  -- The probe found rows and separators to compare at every step.
  assert failed (all (\(ks, fs) -> not (null ks) && not (null fs)) yss)
  let steady ds = and [abs (d - e) <= 1.0e-3 | (d, e) <- zip ds (drop 1 ds)]
  forM_ (zip yss (drop 1 yss)) $ \((keyA, fillA), (keyB, fillB)) -> do
    let textDs = zipWith subtract keyA keyB
        fillDs = zipWith subtract fillA fillB
        n = min (length textDs) (length fillDs)
    case (textDs, fillDs) of
      (t0 : _, f0 : _) -> assert failed (all (steady . take n) [textDs, fillDs] && abs (t0 - f0) <= 1e-3)
      _ -> pure ()

-- | The main extent of the scroll node @wid@ (its content width for a 2D
-- one, its content height for a 1D one) and the size inside its 6px padding.
scrollNodeState :: Context -> WidgetId -> Bool -> IO (Maybe (Float, Float))
scrollNodeState ctx wid is2D = do
  let na = ctxNodeArena ctx
  found <- findNodeM na $ \i -> do
    nt <- getNodeType na i
    if nt == NodeScrollContainer then (== wid) <$> getWidgetId na i else pure False
  forM found $ \i -> do
    contentMain <- if is2D then getScrollContentW na i else getNodeValue na i
    Rect _ _ rw rh <- getNodeRect na i
    pure (contentMain, (if is2D then rw else rh) - 12)

-- | 2D layout: a grow cell counts its own minimum width (zero too), not its
-- widest label, and a grow wrapper without one its content. A fit-width
-- scroller capped in height makes room for its bar. Children line up along
-- the direction (a grid layout lines them down). Padding counts once: a
-- fitting child shows no overflow and does not wheel, an overflowing one
-- wheels on to the trailing padding.
runScroll2DLayoutTest :: Context -> IORef Int -> IO ()
runScroll2DLayoutTest _ failed = do
  let longName = T.replicate 12 "long name "
      row3 = replicateM_ 3 . rowWith (fillW . gap 10 . tight)
      rows cell = scrollArea2D (fillW . fixedH 120) . columnWith (fillW . tight) . row3 $ do
        void cell
        rowWith (fixedW 80 . tight) (label "size")
      rangeX w ui = do
        c <- newContext
        (wid, ()) <- warmup2 c (withInput w 200) ui
        maybe (-1) (v2X . scrollRange) <$> getScrollMetricsIO c wid
      minCell m = columnWith (grow . minW m . tight) (label longName)
  -- The row's least width is 100 + 10 + 80 = 190: it fits at 400, not at 150.
  ranges <-
    sequence
      [ rangeX 400 (rows (minCell 100))
      , rangeX 150 (rows (minCell 0))
      , rangeX 150 (rows (minCell 100))
      , rangeX 400 (rows (columnWith (grow . tight) (rowWith (fixedW 600 . tight) (label "wide"))))
      ]
  assertEq failed [True, True, False, False] (map (== 0) ranges)
  assert failed (all (>= 0) ranges)
  fit <- newContext
  let items = mapM_ (label . T.pack . ("item " <>) . show) [10 .. 59 :: Int]
  _ <- warmup2 fit (withInput 400 300) (columnWith tight (scrollWith (maxH 200) items))
  -- Seven glyphs of the test font, as wide as its lines are tall.
  assertEq failed (replicate 50 (7 * 12)) . map rectW . drop 2 =<< arenaRects fit
  let sideways l = l {layoutDirection = Row}
  forM_ [(sideways, V2 300 0, map rectX, [0, 100 .. 500]), (gridCols 3, V2 0 40, map rectY, [0, 40 .. 200])] $
    \(lay, range, along, want) -> do
      c <- newContext
      let boxes = replicateM_ 6 (box (fixedWH 100 40) (colorRGBA 255 0 0 255))
          area = scrollArea2D (lay . tight . gap 0 . fixedWH 300 200) boxes
      (sid, ()) <- warmup2 c (withInput 400 300) (columnWith tight area)
      assertEq failed want . along . drop 2 =<< arenaRects c
      assertJustM failed (getScrollMetricsIO c sid) $ \m -> assertEq failed range (scrollRange m)
  padded <- newPixelContext
  let inp0 = (withInput 320 240) {inputMousePos = V2 100 100}
      within (content, inner) = assert failed (content <= inner + 0.5)
      paddedArea = scrollArea2D (padAll 6 . fixedH 168 . fillW) . columnWith (tight . fillW)
      fits = paddedArea (mapM_ label ["alpha", "beta", "gamma"])
  (wid, ()) <- warmup2 padded inp0 fits
  assertJustM failed (scrollNodeState padded wid True) within
  _ <- runFrame padded inp0 {inputScroll = V2 5 5} fits
  assertEq failed (V2 0 0) =<< getScrollOffset2DIO padded wid
  (wid1, ()) <- warmup2 padded inp0 (scrollArea (padAll 6 . fixedH 80 . fillW) (labelWith tight "fits"))
  assertJustM failed (scrollNodeState padded wid1 False) within
  over <- newPixelContext
  let overflows = paddedArea (labelWith (tight . fixedW 500) "wide child" >> numbered "line " 30)
  (wid2, ()) <- warmup2 over inp0 overflows
  assertJustM failed (scrollNodeState over wid2 True) $ \(contentW, innerW) ->
    assertGt failed contentW (innerW + 40)
  assertJustM failed (scrollNodeState over wid2 False) $ \(contentH, innerH) -> do
    assertGt failed contentH (innerH + 100)
    -- Far past the end, the clamp lands on content + padB - view, where the
    -- active horizontal bar takes its lane out of the view.
    replicateM_ 40 (runFrame over inp0 {inputScroll = V2 0 50} overflows)
    V2 _ offEnd <- getScrollOffset2DIO over wid2
    assert failed (abs (offEnd - (contentH + 6 - (innerH - scrollBarGutter ScrollBarList 6))) < 1.5)

-- | A notch covers the context's step, or the scroller's own. With a glide
-- time it eases onto its target, animating until it lands exactly; a notch
-- mid-glide adds to the throw, an offset set outright wins, and content
-- shrinking under the glide pulls it back within reach.
runScrollTuningTest :: Context -> IORef Int -> IO ()
runScrollTuningTest ctx failed = do
  rows <- newIORef (40 :: Int)
  extraH <- newIORef (0 :: Float)
  let ui = do
        n <- liftIO (readIORef rows)
        eh <- liftIO (readIORef extraH)
        fst <$> scrollArea (fillW . fixedH 80) (column (replicateM_ n (label "scroll line") >> when (eh > 0) (spacerH eh)))
  setScrollTuningIO ctx defaultScrollTuning {scrollWheelStep = 40}
  runSim ctx failed (withInput 200 120) ui $ do
    sid <- result
    let notch = frameWith (\i -> i {inputScroll = V2 0 1})
        offset = scrollOffsetOf sid
        gliding = liftIO (scrollGlidingIO ctx sid)
        io = liftIO
    _ <- moveTo (OnWidget sid)
    checkEq 40 =<< (notch >> offset)
    io (setScrollStepIO ctx sid 12)
    checkEq 52 =<< (notch >> offset)
    io (setScrollStepIO ctx sid 0)
    checkEq 92 =<< (notch >> offset)
    io (setScrollTuningIO ctx defaultScrollTuning {scrollWheelStep = 60, scrollSmoothTime = 0.2})
    io (setScrollOffsetIO ctx sid 0)
    modifyInput (\i -> i {inputDeltaTime = 1 / 60})
    partial <- notch >> offset
    check (partial > 0 && partial < 60)
    check =<< gliding
    check =<< io (anyAnimating ctx)
    replicateM_ 30 frame
    checkEq 60 =<< offset
    check . not =<< gliding
    replicateM_ 2 notch >> replicateM_ 30 frame
    checkEq 180 =<< offset
    _ <- notch
    io (setScrollOffsetIO ctx sid 20)
    replicateM_ 5 frame
    checkEq 20 =<< offset
    _ <- frameWith (\i -> i {inputScroll = V2 0 8})
    check =<< gliding
    io (writeIORef rows 12)
    replicateM_ 40 frame
    Just m <- io (getScrollMetricsIO ctx sid)
    checkGt (v2Y (scrollRange m)) 0
    check . (<= v2Y (scrollRange m) + 0.5) =<< offset
    -- Reversing mid-glide returns smoothly to 0 without going negative.
    io (setScrollOffsetIO ctx sid 0)
    _ <- frameWith (\i -> i {inputScroll = V2 0 2})
    _ <- frame
    _ <- frameWith (\i -> i {inputScroll = V2 0 (-2)})
    replicateM_ 40 frame
    checkEq 0 =<< offset
    check . not =<< gliding
    check . not =<< io (anyAnimating ctx)
    -- A fractional scroll range does not kill a glide leaving the bottom edge
    -- when pixel-grid snapping rounds above the raw range.
    io (setDrawSnapScale ctx 1)
    io (writeIORef extraH 0.6)
    _ <- frame
    io (scrollToEndIO ctx sid ScrollInstant)
    _ <- frame
    Just mFrac <- io (getScrollMetricsIO ctx sid)
    let fracRange = v2Y (scrollRange mFrac)
    io (scrollByIO ctx sid (V2 0 (-2)) ScrollSmooth)
    _ <- frameWith (\i -> i {inputDeltaTime = 1 / 240})
    check =<< gliding
    modifyInput (\i -> i {inputDeltaTime = 1 / 60})
    replicateM_ 40 frame
    offAfterFrac <- offset
    check (abs (offAfterFrac - fromIntegral (round (fracRange - 2) :: Int)) <= 0.5)
    check . not =<< gliding
    io (writeIORef extraH 0)
    _ <- frame
    -- A trackpad scroll against the 0 boundary still cancels an active glide.
    io (setScrollOffsetIO ctx sid 0)
    io (scrollToIO ctx sid (V2 0 120) ScrollSmooth)
    check =<< gliding
    _ <- frameWith (\i -> i {inputScroll = V2 0 (-0.25), inputScrollSource = ScrollTrackpad})
    checkEq 0 =<< offset
    check . not =<< gliding
    check . not =<< io (anyAnimating ctx)
    -- Under default ScrollSmoothDiscrete, trackpad deltas apply directly without
    -- starting a glide, and sub-pixel steps accumulate across frames even with
    -- pixel-grid snapping.
    _ <- frameWith (\i -> i {inputScroll = V2 0 0.25, inputScrollSource = ScrollTrackpad})
    checkEq 15 =<< offset
    check . not =<< gliding
    replicateM_ 4 (frameWith (\i -> i {inputScroll = V2 0 0.005, inputScrollSource = ScrollTrackpad}))
    checkEq 16 =<< offset
    -- ScrollSmoothTrackpad: discrete mouse notches apply instantly and cancel
    -- glides; unphased trackpad deltas glide smoothly; platform-phased trackpad
    -- deltas (e.g. macOS native momentum) apply directly without double-smoothing.
    io (setScrollTuningIO ctx defaultScrollTuning {scrollWheelStep = 60, scrollSmoothTime = 0.2, scrollSmoothMode = ScrollSmoothTrackpad})
    io (setScrollOffsetIO ctx sid 0)
    checkEq 60 =<< (notch >> offset)
    check . not =<< gliding
    io (setScrollOffsetIO ctx sid 0)
    tpPartial <- frameWith (\i -> i {inputScroll = V2 0 1, inputScrollSource = ScrollTrackpad}) >> offset
    check (tpPartial > 0 && tpPartial < 60)
    check =<< gliding
    -- A mouse notch mid-glide cancels the trackpad glide and lands immediately.
    mouseAfter <- notch >> offset
    checkEq (fromIntegral (round (tpPartial + 60) :: Int)) mouseAfter
    check . not =<< gliding
    -- Unphased trackpad glides smoothly to exact target and settles.
    io (setScrollOffsetIO ctx sid 0)
    _ <- frameWith (\i -> i {inputScroll = V2 0 0.5, inputScrollSource = ScrollTrackpad})
    check =<< gliding
    replicateM_ 35 frame
    checkEq 30 =<< offset
    check . not =<< gliding
    -- Platform-phased trackpad (fingers or native momentum) applies 1:1 directly.
    io (setScrollOffsetIO ctx sid 0)
    _ <- wheelWith (OnWidget sid) (V2 0 0.25) ScrollTrackpad ScrollPhaseBegan
    checkEq 15 =<< offset
    check . not =<< gliding
    _ <- wheelWith (OnWidget sid) (V2 0 0.25) ScrollTrackpad ScrollPhaseChanged
    checkEq 30 =<< offset
    check . not =<< gliding
    _ <- wheelWith (OnWidget sid) (V2 0 0.25) ScrollTrackpad ScrollPhaseEnded
    checkEq 45 =<< offset
    check . not =<< gliding
    _ <- wheelWith (OnWidget sid) (V2 0 0.25) ScrollTrackpad ScrollPhaseMomentum
    checkEq 60 =<< offset
    check . not =<< gliding
    -- ScrollSmoothNone makes all wheel input instant while keeping explicit
    -- ScrollSmooth commands gliding.
    io (setScrollTuningIO ctx defaultScrollTuning {scrollWheelStep = 60, scrollSmoothTime = 0.2, scrollSmoothMode = ScrollSmoothNone})
    io (setScrollOffsetIO ctx sid 0)
    checkEq 60 =<< (notch >> offset)
    check . not =<< gliding
    _ <- wheelTrackpad (OnWidget sid) (V2 0 0.5)
    checkEq 90 =<< offset
    check . not =<< gliding
    io (scrollToIO ctx sid (V2 0 180) ScrollSmooth)
    check =<< gliding
    -- wheelScrollBehavior matches every mode/source/phase combination.
    checkEq ScrollInstant (wheelScrollBehavior ScrollSmoothNone ScrollMouse ScrollPhaseNone)
    checkEq ScrollInstant (wheelScrollBehavior ScrollSmoothNone ScrollTrackpad ScrollPhaseNone)
    checkEq ScrollSmooth (wheelScrollBehavior ScrollSmoothDiscrete ScrollMouse ScrollPhaseNone)
    checkEq ScrollInstant (wheelScrollBehavior ScrollSmoothDiscrete ScrollTrackpad ScrollPhaseNone)
    checkEq ScrollInstant (wheelScrollBehavior ScrollSmoothTrackpad ScrollMouse ScrollPhaseNone)
    checkEq ScrollSmooth (wheelScrollBehavior ScrollSmoothTrackpad ScrollTrackpad ScrollPhaseNone)
    checkEq ScrollInstant (wheelScrollBehavior ScrollSmoothTrackpad ScrollTrackpad ScrollPhaseBegan)
    checkEq ScrollInstant (wheelScrollBehavior ScrollSmoothTrackpad ScrollTrackpad ScrollPhaseMomentum)
    checkEq ScrollSmooth (wheelScrollBehavior ScrollSmoothAll ScrollMouse ScrollPhaseNone)
    checkEq ScrollSmooth (wheelScrollBehavior ScrollSmoothAll ScrollTrackpad ScrollPhaseNone)
    checkEq ScrollInstant (wheelScrollBehavior ScrollSmoothAll ScrollTrackpad ScrollPhaseEnded)
    -- ScrollSmoothAll smooths both mouse notches and unphased trackpad deltas,
    -- while keeping platform-phased trackpad deltas direct.
    io (setScrollTuningIO ctx defaultScrollTuning {scrollWheelStep = 60, scrollSmoothTime = 0.2, scrollSmoothMode = ScrollSmoothAll})
    io (setScrollOffsetIO ctx sid 0)
    mAll <- notch >> offset
    check (mAll > 0 && mAll < 60)
    check =<< gliding
    io (setScrollOffsetIO ctx sid 0)
    tpAll <- wheelTrackpad (OnWidget sid) (V2 0 0.5) >> offset
    check (tpAll > 0 && tpAll < 30)
    check =<< gliding
    _ <- wheelWith (OnWidget sid) (V2 0 0.25) ScrollTrackpad ScrollPhaseMomentum
    check . not =<< gliding
    -- Non-finite scrollSmoothTime falls back to instant scrolling without
    -- leaving an animation running.
    io (setScrollTuningIO ctx defaultScrollTuning {scrollWheelStep = 60, scrollSmoothTime = 0 / 0})
    io (scrollToIO ctx sid (V2 0 40) ScrollSmooth)
    checkEq 40 =<< offset
    check . not =<< gliding
    check . not =<< io (anyAnimating ctx)
    io (setScrollTuningIO ctx defaultScrollTuning {scrollWheelStep = 60, scrollSmoothTime = 1 / 0})
    io (scrollToIO ctx sid (V2 0 80) ScrollSmooth)
    checkEq 80 =<< offset
    check . not =<< gliding
    check . not =<< io (anyAnimating ctx)

-- | The published metrics and the commands reading them: to the end, the
-- start, a page, and a widget or a content rect brought into view. Brought
-- into view on a frame the wheel moved, a row lands where asked: the last
-- frame's rects go with the offset they were placed at.
runScrollCommandsTest :: Context -> IORef Int -> IO ()
runScrollCommandsTest ctx failed = do
  setScrollTuningIO ctx defaultScrollTuning {scrollSmoothTime = 0}
  jump <- newIORef False
  let lines16 = column (forM [1 .. 16 :: Int] (\i -> label' (T.pack ("line " <> show i))))
      ui = do
        (sid, rows) <- scrollArea (fillW . fixedH 80) lines16
        go <- liftIO (readIORef jump)
        when go $ liftIO (scrollIntoViewIO ctx sid (respId (rows !! 11)) ScrollStart ScrollInstant)
        pure (sid, rows)
  runSim ctx failed (withInput 200 160) ui $ do
    (sid, rows) <- result
    Just m <- liftIO (getScrollMetricsIO ctx sid)
    r <- prevRect sid
    let range = v2Y (scrollRange m)
        view = scrollViewport m
        after cmd = liftIO cmd >> frame >> scrollOffsetOf sid
        target = respId (rows !! 11)
        atTop wid = prevRect wid >>= \rr -> check (abs (rectY rr - rectY view) < 1.5)
    checkEq (ScrollAxisY, V2 0 0, 0) (scrollAxes m, scrollOffset m, v2X (scrollRange m))
    checkGt range 0
    -- The viewport is the scroller's box inside its padding and bar lane.
    check (rectW view <= rectW r && rectH view <= rectH r)
    checkEq range =<< after (scrollToEndIO ctx sid ScrollInstant)
    checkEq 0 =<< after (scrollToStartIO ctx sid ScrollInstant)
    checkEq (min range (rectH view)) =<< after (scrollPagesIO ctx sid (V2 0 1) ScrollInstant)
    placed <- after (scrollIntoViewIO ctx sid target ScrollStart ScrollInstant)
    atTop target
    -- Already in view: the nearest alignment leaves the offset alone.
    checkEq placed =<< after (scrollIntoViewIO ctx sid target ScrollNearest ScrollInstant)
    -- A row above the viewport comes back to the top edge.
    _ <- after (scrollIntoViewIO ctx sid (respId (rows !! 1)) ScrollNearest ScrollInstant)
    atTop (respId (rows !! 1))
    rowH <- rectH <$> prevRect target
    off <- after (scrollRectIntoViewIO ctx sid (Rect 0 (rowH * 8) 10 rowH) ScrollStart ScrollInstant)
    check (abs (off - rowH * 8) < 1.5)
    _ <- after (scrollToStartIO ctx sid ScrollInstant)
    _ <- moveTo (OnWidget sid)
    liftIO (writeIORef jump True)
    _ <- frameWith (\i -> i {inputScroll = V2 0 1})
    liftIO (writeIORef jump False)
    _ <- frame
    atTop target

-- | On a fresh context, hover where @aim@ points given the scrollers the
-- view returns, turn the wheel by @d@ there, and say which scrollers moved.
wheelMoves :: IORef Int -> NanoUI [WidgetId] -> ([WidgetId] -> Sim [WidgetId] Target) -> V2 -> IO [Bool]
wheelMoves failed ui aim d = do
  ctx <- newContext
  runSim ctx failed (withInputOff 400 300) ui $ do
    _ <- flip wheel d =<< aim =<< result
    map (/= V2 0 0) <$> (mapM scrollOffset2DOf =<< result)

-- | Which scroller takes the wheel: the topmost under the pointer, though
-- declared first, unless a 'PointerBlock' panel over it (not inside it)
-- takes it; one in the overflow of a short root; not a nested one that fits
-- or one clipped under the page's bar lane, where the page's thumb takes a
-- press. The unused axis goes on outward, to a horizontal scroller inside a
-- vertical page (past rows that hold none; the one under the pointer first),
-- between 1D and 2D scrollers either way, and stops at a popup.
runWheelRoutingTest :: Context -> IORef Int -> IO ()
runWheelRoutingTest _ failed = do
  let rows n = column (replicateM_ n (label "row"))
      across w h l = (fixedWH w h l) {layoutDirection = Row}
      cells = replicateM_ 30 (label "wide cell")
      wide = box (fixedWH 600 10) (colorRGBA 90 90 90 255)
      page body = (\(o, is) -> o : is) <$> scrollArea (fixedWH 300 200) (column body)
      pair (a, b) = [a, b]
      on k sids = pure (OnWidget (sids !! k))
      point p _ = pure (At p)
      firstRect = prevRect . (!! 0)
      expectMoves want ui aim d = assertEq failed want =<< wheelMoves failed ui aim d
      overlapping mode = fmap pair . columnWith tight $ do
        (top, ()) <- scrollArea (pinAt 20 20 . fixedWH 120 100) (rows 30)
        (under, ()) <- scrollArea (fixedWH 360 240) (rows 60)
        panelWith (pointer mode . pinAt 200 20 . fixedWH 100 80) (pure ())
        pure (top, under)
  forM_
    [ (PointerAuto, V2 60 60, [True, False])
    , (PointerAuto, V2 250 60, [False, True])
    , (PointerBlock, V2 250 60, [False, False])
    , (PointerBlock, V2 250 200, [False, True])
    ]
    $ \(mode, p, want) -> expectMoves want (overlapping mode) (point p) (V2 0 1)
  let carded = fmap (pure . fst) . columnWith tight $ do
        r <- scrollArea (fixedWH 300 200) . column $ do
          panelWith (pointer PointerBlock . fixedWH 200 60) (pure ())
          rows 30
        box (pinAt 350 250 . fixedWH 10 10) (colorRGBA 255 0 0 255)
        pure r
      overflowing = fmap pure . columnWith (tight . fixedH 100) $ do
        box (fixedWH 10 150) (colorRGBA 90 90 90 255)
        fst <$> scrollArea (fixedWH 300 100) (rows 30)
      belowRoot sids = firstRect sids >>= \r -> Within r <$ checkGt (rectY r) 100
  expectMoves [True] carded (point (V2 60 30)) (V2 0 1)
  expectMoves [True] overflowing belowRoot (V2 0 1)
  let innerThen layout body = page ((: []) . fst <$> scrollArea layout body <* rows 30)
      fitting = innerThen (fillW . fixedH 100) (replicateM_ 2 (label "fits"))
      wider = innerThen (fixedWH 400 150) (replicateM_ 30 (label "inner row"))
      halfBar = scrollBarGutter ScrollBarList 0 / 2
      lane sids = (\(Rect px py pw _) -> at (px + pw - halfBar) (py + 10)) <$> firstRect sids
  expectMoves [True, False] fitting (on 1) (V2 0 1)
  expectMoves [True, False] wider lane (V2 0 1)
  ctx <- newContext
  runSim ctx failed (withInputOff 400 300) wider $ do
    _ <- press =<< lane =<< result
    checkEq UiCursorGrabbing =<< pointerCursor
  let inside = page $ do
        replicateM_ 3 (row (label "plain" >> void (button' "b")))
        (inner, ()) <- column (scrollArea (across 200 40) cells)
        rows 20
        pure [inner]
      cornerOf sids = (\(Rect x y _ _) -> at (x + 10) (y + 5)) <$> firstRect sids
      strips = page $ do
        (strip, ()) <- scrollArea (across 200 40) (label "fits")
        replicateM_ 3 (label "row")
        (carousel, ()) <- scrollArea (across 200 40) cells
        rows 20
        pure [strip, carousel]
  expectMoves [False, True] inside cornerOf (V2 1 0)
  expectMoves [False, False, False] strips (on 1) (V2 1 0)
  let inRow = fmap pair . scrollArea (across 300 200) $ do
        (inner, ()) <- scrollArea2D (fixedWH 150 100) (column (wide >> rows 30))
        replicateM_ 30 (label "outer cell")
        pure inner
      in2D = fmap pair . scrollArea2D (fixedWH 300 200) . column $ do
        (list, ()) <- scrollArea (fixedWH 100 80) (rows 30)
        wide
        rows 30
        pure list
  expectMoves [False, True] inRow (on 1) (V2 1 0)
  expectMoves [False, True] in2D (on 1) (V2 0 1)
  expectMoves [True, False] in2D (on 1) (V2 1 0)
  let popupAt = defaultPopupConfig (AnchorPoint (V2 200 20))
      popped = page $ do
        rows 30
        maybe [] pure . snd <$> popup' (constVar True) popupAt (fst <$> scrollArea (across 150 40) cells)
  assertEq failed False . (!! 0) =<< wheelMoves failed popped (on 1) (V2 0 1)
  assertEq failed False . (!! 1) =<< wheelMoves failed popped (point (V2 20 150)) (V2 1 0)
  assertEq failed True . (!! 0) =<< wheelMoves failed popped (point (V2 20 150)) (V2 0 1)

runScrollGrowOverlayTest :: Context -> IORef Int -> IO ()
runScrollGrowOverlayTest ctx failed = do
  let inp = withInputOff 400 300
      bareVert = ScrollConfig ScrollNone ScrollAuto True False
      splitUi =
        columnWith (fixedWH 300 200 . tight . gap 0) $
          (,)
            <$> (fst <$> scrollAreaConfigured bareVert (grow . minW 0 . minH 0) (numbered "top " 30))
            <*> (fst <$> scrollAreaConfigured bareVert (grow . minW 0 . minH 0) (numbered "bot " 2))
  (topId, botId) <- warmup2 ctx inp splitUi
  assertJustM failed (getPrevRect ctx topId) $ \(Rect _ _ _ th) ->
    assert failed (abs (th - 100) <= 1)
  assertJustM failed (getPrevRect ctx botId) $ \(Rect _ _ _ bh) ->
    assert failed (abs (bh - 100) <= 1)
  c2 <- newContext
  let overlayCfg = ScrollConfig ScrollNone ScrollOverlay True False
      autoCfg = ScrollConfig ScrollNone ScrollAuto True False
      overlayUi = column $ do
        ovResp <- scrollConfigured overlayCfg (fixedWH 200 80 . tight) (buttonWith' (fillW . fixedH 20) "ov-btn" <* numbered "ov " 20)
        auResp <- scrollConfigured autoCfg (fixedWH 200 80 . tight) (buttonWith' (fillW . fixedH 20) "au-btn" <* numbered "au " 20)
        pure (respRect ovResp, respRect auResp)
  (Rect _ _ ow _, Rect _ _ aw _) <- warmup2 c2 inp overlayUi
  assert failed (abs (ow - 200) <= 0.5)
  assertLt failed aw 198

-- | Focusable scroll containers ('scrollFocusable') take focus on click and
-- Tab, isolate keyboard list navigation ('useListNav' / 'useListNavWith') per
-- focused list, and scroll the selected row into view.
runScrollFocusableListNavTest :: Context -> IORef Int -> IO ()
runScrollFocusableListNavTest ctx failed = do
  selA <- newVar (Just 0 :: Maybe Int)
  selB <- newVar (Nothing :: Maybe Int)
  actA <- newIORef ([] :: [Int])
  let rowH = 24 :: Float
      listCfg = defaultScrollConfig {scrollPolicyX = ScrollNone, scrollFocusable = True}
      listBox tag selVar onAct useWith = withKey (tag :: T.Text) $ do
        sid <- currentId
        sel <- readVar selVar
        nav <-
          if useWith
            then useListNavWith sid 30 sel (NavRowRect (\i -> Rect 0 (fromIntegral i * rowH) 1 rowH))
            else useListNav sid 30 sel rowH
        when (lnChanged nav) (writeVar selVar (lnIndex nav))
        when (lnActivated nav) (forM_ (lnIndex nav) (liftIO . onAct))
        scrollConfigured listCfg (fixedWH 160 120 . tight . gap 0) $
          forM_ [0 .. 29 :: Int] $ \i ->
            void (mouseArea (fillW . fixedH rowH) (label (tag <> "-" <> T.pack (show i))))
        pure sid
      ui = rowWith (tight . gap 12) $
        (,)
          <$> listBox "A" selA (\i -> modifyIORef' actA (++ [i])) False
          <*> listBox "B" selB (const (pure ())) True
  runSim ctx failed (withInput 400 200) ui $ do
    (sidA, sidB) <- result
    -- Clicking inside List A focuses List A.
    _ <- click (At (V2 40 40)) >> settle
    checkEq sidA =<< focusedId
    -- Down moves List A to Just 1 without moving List B.
    _ <- pressKey KeyDown >> settle
    checkEq (Just 1, Nothing) =<< ((,) <$> readV selA <*> readV selB)
    -- End jumps to row 29 and scrolls List A down; List B stays at Nothing.
    _ <- pressKey KeyEnd >> settle
    checkEq (Just 29, Nothing) =<< ((,) <$> readV selA <*> readV selB)
    offA <- onContext (\c -> v2Y <$> getScrollOffset2DIO c sidA)
    offB <- onContext (\c -> v2Y <$> getScrollOffset2DIO c sidB)
    checkGt offA 400
    checkEq 0 offB
    -- PageUp steps back by viewport height / rowH (5 rows), Enter activates.
    _ <- pressKey KeyPageUp >> settle
    checkEq (Just 24) =<< readV selA
    _ <- pressKey KeyEnter >> settle
    checkEq [24] =<< liftIO (readIORef actA)
    -- Home jumps back to 0 and scrolls back to top.
    _ <- pressKey KeyHome >> settle
    checkEq (Just 0) =<< readV selA
    offA0 <- onContext (\c -> v2Y <$> getScrollOffset2DIO c sidA)
    checkEq 0 offA0
    -- Tab moves focus to List B (Nothing selection); Down selects row 0, Down moves to row 1.
    _ <- pressKey KeyTab >> settle
    checkEq sidB =<< focusedId
    _ <- pressKey KeyDown >> settle
    checkEq (Just 0, Just 0) =<< ((,) <$> readV selA <*> readV selB)
    _ <- pressKey KeyDown >> settle
    checkEq (Just 0, Just 1) =<< ((,) <$> readV selA <*> readV selB)
    -- Reset List B to Nothing; Up from Nothing selects the last row (29) and scrolls there.
    liftIO (writeVarIO selB Nothing)
    _ <- pressKey KeyUp >> settle
    checkEq (Just 29) =<< readV selB
    offB29 <- onContext (\c -> v2Y <$> getScrollOffset2DIO c sidB)
    checkGt offB29 400
