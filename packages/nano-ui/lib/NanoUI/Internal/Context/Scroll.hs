-- | Scroll offsets and links kept in the widget store, the
-- wheel and glide tuning kept in the context, and the commands that move a
-- scroller: to an offset, by a delta or page, or onto a widget.
module NanoUI.Internal.Context.Scroll
  ( getScrollOffset
  , setScrollOffset
  , getScrollOffset2D
  , setScrollOffset2D
  , linkScrollAxes
    -- * Tuning
  , ScrollTuning (..)
  , defaultScrollTuning
  , getScrollTuning
  , setScrollTuning
  , getScrollStep
  , setScrollStep
  , resolveScrollStep
    -- * Geometry
  , ScrollAxes (..)
  , ScrollMetrics (..)
  , getScrollMetrics
  , readScrollMetrics
  , cacheScrollMetrics
  , placeScrollContent
  , beginScrollMetrics
  , getScrollOffsetIn
  , storedScrollOffsetIn
  , setScrollOffsetIn
  , writeScrollOffsetIn
  , setScrollOffsetPending
  , applyPendingScrollOffset
    -- * Commands
  , ScrollBehavior (..)
  , ScrollAlign (..)
  , scrollTo
  , scrollBy
  , scrollPages
  , scrollToStart
  , scrollToEnd
  , scrollIntoView
  , scrollRectIntoView
    -- * Glide
  , noteWheelPrecise
  , applyScrollTarget
  , scrollTargetOffset
  , scrollGliding
  , clampScrollGlide
  , cancelScrollGlide
  , clampScrollOffset
  , stepScrollGlides
  ) where

import Control.Monad (forM_, unless, when)
import Data.IORef (modifyIORef', readIORef, writeIORef)
import Data.IntMap.Strict qualified as IM
import Data.IntSet qualified as IS
import Data.Maybe (fromMaybe)
import GHC.Clock (getMonotonicTime)
import NanoUI.Internal.Context.Core (damageWidget, modifyStore, getPrevRect, getStore, publishLayoutSlots, recordLayoutRead, setStore, writeSlots)
import NanoUI.Internal.Context.Types
import NanoUI.Internal.Draw qualified as Draw
import NanoUI.Internal.Id (WidgetId)
import NanoUI.Internal.Store (SlotSpec, SlotWrites, WidgetStore, deleteSpec, fieldFloat, findSlot, findSpec, insertSpec, lookupSpec, ownSlotSpec, slotWriteOr, specKey, specWrite, specWriteOr)
import NanoUI.Internal.Store.Slots (slotScrollAxes, slotScrollCross, slotScrollLinkX, slotScrollLinkY, slotScrollPending, slotScrollRange, slotScrollStep, slotTextAreaScroll)
import NanoUI.Internal.Types (DamageBounds (..), Rect (..), V2 (..), clamp, onGrid, v2Add, v2X, v2Y)

{-# INLINE snapScrollOffset #-}
snapScrollOffset :: Context -> Float -> IO Float
snapScrollOffset ctx v = do
  s <- Draw.getDrawSnapScale (ctxDrawArena ctx)
  pure (onGrid s v)

-- | A scroller's stored offset. A text area keeps both axes in its own point
-- slot. A scroll container keeps its main axis (the vertical one when it
-- scrolls both) under its key and the other under 'SlotScrollCross', so a 1D
-- scroller's offset reads @(cross, main)@ and a 2D one's @(x, y)@. Floats keep
-- a scroll frame a 'storeFloat'-only change, which the damage pass clips.
{-# INLINE storedScrollOffset #-}
storedScrollOffset :: Int -> WidgetStore -> V2
storedScrollOffset key s =
  fromMaybe
    (V2 (findSpec slotScrollCross 0 key s) (findSlot fieldFloat 0 key s))
    (lookupSpec slotTextAreaScroll key s)

-- | Pixel-snapped main-axis offset of a 1D scroller, or vertical offset of a
-- text area/2D scroller. Defaults to zero before state exists.
getScrollOffset :: Context -> WidgetId -> IO Float
getScrollOffset ctx wid = snapScrollOffset ctx . v2Y . storedScrollOffset (intKey wid) =<< getStore ctx

-- | Set the main-axis scroll offset and cancel any active glide.
setScrollOffset :: Context -> WidgetId -> Float -> IO ()
setScrollOffset ctx wid off = do
  cancelScrollGlide ctx wid
  writeScrollOffset ctx wid off

writeScrollOffset :: Context -> WidgetId -> Float -> IO ()
writeScrollOffset ctx wid off = do
  V2 x _ <- storedScrollOffset (intKey wid) <$> getStore ctx
  writeScrollOffset2D ctx wid (V2 x off)

-- | Pixel-snapped x/y offset for text areas and 2D scrollers. For a 1D
-- scroller, the fallback stores cross-axis in x and main-axis in y, so a row
-- scroller's offset reads @(cross, main)@: its horizontal offset is in y.
-- 'getScrollMetrics' and the scroll commands use window axes for every
-- scroller.
getScrollOffset2D :: Context -> WidgetId -> IO V2
getScrollOffset2D ctx wid = do
  V2 x y <- storedScrollOffset (intKey wid) <$> getStore ctx
  s <- Draw.getDrawSnapScale (ctxDrawArena ctx)
  pure (V2 (onGrid s x) (onGrid s y))

-- | Move a scroller to an offset on both axes, in the order
-- 'getScrollOffset2D' reads them: @(cross, main)@ for a 1D row scroller.
-- Cancels a glide in flight. 'scrollTo' takes window axes for every scroller.
setScrollOffset2D :: Context -> WidgetId -> V2 -> IO ()
setScrollOffset2D ctx wid off = do
  cancelScrollGlide ctx wid
  writeScrollOffset2D ctx wid off

writeScrollOffset2D :: Context -> WidgetId -> V2 -> IO ()
writeScrollOffset2D ctx wid off@(V2 x y) = do
  store <- getStore ctx
  let key = intKey wid
      -- A linked scroller ('linkScrollAxes') follows along: the header's
      -- main axis is the body's cross axis.
      {-# INLINE mirror #-}
      mirror :: SlotSpec Int -> SlotSpec Float -> Float -> SlotWrites
      mirror link to v =
        let k = findSpec link 0 key store
         in if k == 0 then mempty else specWriteOr to 0 k v
  -- Text areas only reach the first branch because `textAreaWith` seeds this
  -- slot at init; without the seed a freshly mounted editor falls through to
  -- the container slots below and its offsets are never rendered. Scroll-offset
  -- damage only tracks scroll containers, so a text area damages its own bounds.
  case lookupSpec slotTextAreaScroll key store of
    Just cur ->
      when (cur /= off) $ do
        setStore ctx (insertSpec slotTextAreaScroll key off store)
        damageWidget ctx wid DamageSelf
    Nothing ->
      writeSlots ctx $
        slotWriteOr fieldFloat 0 key y
          <> specWriteOr slotScrollCross 0 key x
          <> mirror slotScrollLinkX (ownSlotSpec fieldFloat) x
          <> mirror slotScrollLinkY slotScrollCross y

-- | Link a two-axis body with a separate horizontal scroller, such as a table
-- header. Arguments are body id then horizontal id; synchronises their x offsets.
linkScrollAxes :: Context -> WidgetId -> WidgetId -> IO ()
linkScrollAxes ctx yWid xWid = do
  let yKey = intKey yWid
      xKey = intKey xWid
  writeSlots ctx $
    specWrite slotScrollLinkX yKey xKey
      <> specWrite slotScrollLinkY xKey yKey
  store <- getStore ctx
  let V2 x2 y = storedScrollOffset yKey store
      x1 = findSlot fieldFloat 0 xKey store
      x = if x2 == 0 && x1 /= 0 then x1 else x2
  when (x /= x2 || x /= x1) $
    setScrollOffset2D ctx yWid (V2 x y)

-- =============================================================================
-- Tuning
-- =============================================================================

-- | Wheel step and glide time for every scroller in this context.
getScrollTuning :: Context -> IO ScrollTuning
getScrollTuning ctx = ssTuning <$> readIORef (ctxScrollState ctx)

-- | Set the wheel step and glide time. Raising 'scrollWheelStep' makes the
-- wheel cover more ground per notch; a nonzero 'scrollSmoothTime' turns every
-- wheel notch and every 'ScrollSmooth' command into a glide.
setScrollTuning :: Context -> ScrollTuning -> IO ()
setScrollTuning ctx tuning =
  modifyIORef' (ctxScrollState ctx) $ \st -> st {ssTuning = tuning}

-- | This scroller's own wheel step, or @0@ when it follows the context's.
getScrollStep :: Context -> WidgetId -> IO Float
getScrollStep ctx wid = findSpec slotScrollStep 0 (intKey wid) <$> getStore ctx

-- | Give one scroller its own wheel step, in pixels per notch. @0@ puts it
-- back on the context's step. A list whose rows are a fixed height reads best
-- at a whole number of rows per notch.
setScrollStep :: Context -> WidgetId -> Float -> IO ()
setScrollStep ctx wid px = writeSlots ctx (specWriteOr slotScrollStep 0 (intKey wid) px)

-- | Pixels one wheel notch scrolls this scroller.
resolveScrollStep :: Context -> WidgetId -> IO Float
resolveScrollStep ctx wid = do
  own <- getScrollStep ctx wid
  if own > 0
    then pure own
    else max 1 . scrollWheelStep <$> getScrollTuning ctx

-- =============================================================================
-- Geometry
-- =============================================================================

-- | Scroll geometry from the most recent layout pass. Offsets and ranges use
-- window axes (@x@ horizontal, @y@ vertical) regardless of the scroller's
-- primary direction.
data ScrollMetrics = ScrollMetrics
  { scrollViewport :: !Rect
  -- ^ The visible content, in window coordinates, inside padding and clear of
  -- the scrollbars.
  , scrollRange :: !V2
  -- ^ Largest offset each axis reaches. @0@ on an axis that does not scroll.
  , scrollOffset :: !V2
  -- ^ The current offset, which the wheel, a glide or a command may have
  -- moved since that layout.
  , scrollAxes :: !ScrollAxes
  }
  deriving (Eq, Show)

-- | Geometry of the scroller @wid@, or 'Nothing' before it has been laid out.
-- Reads the last frame's layout, so it is safe to call while building the
-- next one, from the UI thread. A view that reads it gets another frame when
-- this frame's layout changes the metrics, so rows it picked from them catch
-- up with a resize. From a view, 'NanoUI.getScrollMetrics' is the same.
getScrollMetrics :: Context -> WidgetId -> IO (Maybe ScrollMetrics)
getScrollMetrics ctx wid = do
  m <- readScrollMetrics ctx wid
  recordLayoutRead ctx (specKey slotScrollRange (intKey wid)) ((/= m) <$> readScrollMetrics ctx wid)
  pure m

-- | Read 'ScrollMetrics' without recording a layout dependency (used by scroll
-- commands rather than view construction).
readScrollMetrics :: Context -> WidgetId -> IO (Maybe ScrollMetrics)
readScrollMetrics ctx wid = do
  s <- getStore ctx
  views <- ssViews <$> readIORef (ctxScrollState ctx)
  let key = intKey wid
  case (IM.lookup key views, lookupSpec slotScrollRange key s) of
    (Just view, Just range) -> do
      let axes = toEnum (findSpec slotScrollAxes 0 key s)
      off <- getScrollOffsetIn ctx wid axes
      pure $
        Just
          ScrollMetrics
            { scrollViewport = svViewport view
            , scrollRange = range
            , scrollOffset = off
            , scrollAxes = axes
            }
    _ -> pure Nothing

-- | Start a frame's geometry pass: the first scroll node to publish under a
-- widget id wins for that frame.
beginScrollMetrics :: Context -> IO ()
beginScrollMetrics ctx =
  modifyIORef' (ctxScrollState ctx) $ \st ->
    if IS.null (ssCached st) then st else st {ssCached = IS.empty}

-- | Publish a scroll node's viewport ('ssViews') and its range (to the store)
-- for the current frame. If multiple nodes share @wid@ (such as a table's
-- frozen pane and body), only the first node to call this after
-- 'beginScrollMetrics' writes its metrics and returns 'True'; otherwise both
-- panes would overwrite each other's viewport every frame. Does not mark the
-- context dirty ('publishLayoutSlots'); views that read the metrics register
-- a layout read via 'getScrollMetrics'.
cacheScrollMetrics :: Context -> WidgetId -> ScrollAxes -> Rect -> V2 -> IO Bool
cacheScrollMetrics ctx wid axes viewport range = do
  let key = intKey wid
  st <- readIORef (ctxScrollState ctx)
  let fresh = not (IS.member key (ssCached st))
      -- The content keeps the offset it was placed at until
      -- 'placeScrollContent' records this layout's.
      views = case IM.lookup key (ssViews st) of
        Just view | svViewport view == viewport -> ssViews st
        old -> IM.insert key (ScrollView viewport (maybe (V2 0 0) svPlaced old)) (ssViews st)
  fresh <$ when fresh (do
    writeIORef (ctxScrollState ctx) $! st {ssCached = IS.insert key (ssCached st), ssViews = views}
    -- A range that just shrank (a filtered list, a narrower window) would
    -- leave a glide heading past the new end.
    clampScrollGlide ctx wid range
    publishLayoutSlots ctx $
      specWrite slotScrollRange key range
        <> specWrite slotScrollAxes key (fromEnum axes))

-- | Record the offset, in window axes, that this layout placed scroller
-- @wid@'s content at, once 'cacheScrollMetrics' has published its viewport.
-- 'scrollIntoView' reads it with the last frame's rects.
placeScrollContent :: Context -> WidgetId -> Float -> Float -> IO ()
placeScrollContent ctx wid ox oy = do
  st <- readIORef (ctxScrollState ctx)
  let key = intKey wid
  case IM.lookup key (ssViews st) of
    Just view
      | svPlaced view /= V2 ox oy ->
          writeIORef (ctxScrollState ctx) $! st {ssViews = IM.insert key view {svPlaced = V2 ox oy} (ssViews st)}
    _ -> pure ()

-- | A 1D row scroller keeps its offset in the main-axis slot, so window and
-- stored axes are swapped for it and identical for everything else. The swap
-- is its own inverse.
{-# INLINE swapAxes #-}
swapAxes :: ScrollAxes -> V2 -> V2
swapAxes ScrollAxisX (V2 x y) = V2 y x
swapAxes _ v = v

-- | Queue a window-axis scroll offset for a scroller that has not been laid
-- out yet; 'applyPendingScrollOffset' applies it once the scroller's
-- 'ScrollAxes' are known. Cancels any active glide.
setScrollOffsetPending :: Context -> WidgetId -> V2 -> IO ()
setScrollOffsetPending ctx wid off = do
  cancelScrollGlide ctx wid
  modifyStore ctx (insertSpec slotScrollPending (intKey wid) off)

-- | Apply any pending offset queued by 'setScrollOffsetPending' using the
-- scroller's resolved axes.
applyPendingScrollOffset :: Context -> WidgetId -> ScrollAxes -> IO ()
applyPendingScrollOffset ctx wid axes = do
  store <- getStore ctx
  let key = intKey wid
  case lookupSpec slotScrollPending key store of
    Nothing -> pure ()
    Just off -> do
      writeIORef (ctxStore ctx) $! deleteSpec slotScrollPending key store
      setScrollOffsetIn ctx wid axes off

-- | This scroller's pixel-snapped offset in window axes.
getScrollOffsetIn :: Context -> WidgetId -> ScrollAxes -> IO V2
getScrollOffsetIn ctx wid axes = swapAxes axes <$> getScrollOffset2D ctx wid

-- | This scroller's raw (unsnapped) stored offset in window axes, so sub-pixel
-- trackpad deltas and spring integration accumulate without grid rounding.
storedScrollOffsetIn :: Context -> WidgetId -> ScrollAxes -> IO V2
storedScrollOffsetIn ctx wid axes = swapAxes axes . storedScrollOffset (intKey wid) <$> getStore ctx

-- | Set a scroller's offset in window axes and cancel any active glide. A 1D
-- scroller ignores the inactive axis.
setScrollOffsetIn :: Context -> WidgetId -> ScrollAxes -> V2 -> IO ()
setScrollOffsetIn ctx wid axes off = do
  cancelScrollGlide ctx wid
  writeScrollOffsetIn ctx wid axes off

-- | Write a scroller's offset in window axes without cancelling an active
-- glide. A 1D scroller ignores the inactive axis.
writeScrollOffsetIn :: Context -> WidgetId -> ScrollAxes -> V2 -> IO ()
writeScrollOffsetIn ctx wid axes off
  | axes == ScrollAxisXY = writeScrollOffset2D ctx wid off
  | otherwise = writeScrollOffset ctx wid (v2Y (swapAxes axes off))

-- =============================================================================
-- Commands
-- =============================================================================

-- | Whether a scroll lands on its target at once or glides onto it.
-- 'ScrollSmooth' still lands at once when the context's 'scrollSmoothTime' is
-- @0@, so one setting turns smooth scrolling on for the whole app.
data ScrollBehavior = ScrollInstant | ScrollSmooth
  deriving (Eq, Show)

-- | Where a widget ends up in the viewport once it is scrolled into view.
data ScrollAlign
  = -- | Move as little as possible: nothing at all when it is already whole.
    ScrollNearest
  | -- | Against the leading edge, at the top or left.
    ScrollStart
  | ScrollCenter
  | -- | Against the trailing edge, at the bottom or right.
    ScrollEnd
  deriving (Eq, Show)

-- | Scroll to an absolute offset, clamped to the scroller's range.
scrollTo :: Context -> WidgetId -> V2 -> ScrollBehavior -> IO ()
scrollTo ctx wid off = scrollToward ctx wid (\_ -> pure off)

-- | Scroll by a pixel delta. When a glide is already in flight, adds to the
-- glide's target offset so rapid steps accumulate.
scrollBy :: Context -> WidgetId -> V2 -> ScrollBehavior -> IO ()
scrollBy ctx wid delta = scrollToward ctx wid (\m -> headedBy ctx wid m delta)

-- | Scroll by whole viewports: @V2 0 1@ is one page down, @V2 0 (-0.5)@ half
-- a page up.
scrollPages :: Context -> WidgetId -> V2 -> ScrollBehavior -> IO ()
scrollPages ctx wid (V2 px py) = scrollToward ctx wid $ \m ->
  let Rect _ _ vw vh = scrollViewport m in headedBy ctx wid m (V2 (px * vw) (py * vh))

-- | Where the scroller is headed ('scrollTargetOffset'), moved by @delta@.
-- Uses the unsnapped stored offset as fallback so sub-pixel deltas accumulate.
headedBy :: Context -> WidgetId -> ScrollMetrics -> V2 -> IO V2
headedBy ctx wid m delta = do
  raw <- storedScrollOffsetIn ctx wid (scrollAxes m)
  (`v2Add` delta) <$> scrollTargetOffset ctx wid raw

-- | Scroll back to the top (and left).
scrollToStart :: Context -> WidgetId -> ScrollBehavior -> IO ()
scrollToStart ctx wid = scrollTo ctx wid (V2 0 0)

-- | Scroll to the end of the content.
scrollToEnd :: Context -> WidgetId -> ScrollBehavior -> IO ()
scrollToEnd ctx wid = scrollTo ctx wid (V2 (1 / 0) (1 / 0)) -- clamped to the range

-- | Scroll @target@ into the viewport of the scroller @wid@ it is built
-- inside. Both widgets are read from the last frame's layout, so a widget
-- that was not built then, such as a row a virtualized list left out, cannot
-- be found; scroll to its content rectangle with 'scrollRectIntoView' instead.
scrollIntoView :: Context -> WidgetId -> WidgetId -> ScrollAlign -> ScrollBehavior -> IO ()
scrollIntoView ctx wid target align behavior = do
  mView <- IM.lookup (intKey wid) . ssViews <$> readIORef (ctxScrollState ctx)
  mRect <- getPrevRect ctx target
  case (mView, mRect) of
    -- The offset the last layout placed the content at, not the live one,
    -- which the wheel or a glide may have moved since the rects were taken.
    (Just (ScrollView (Rect vx vy _ _) (V2 ox oy)), Just (Rect rx ry rw rh)) ->
      scrollRectIntoView ctx wid (Rect (rx - vx + ox) (ry - vy + oy) rw rh) align behavior
    _ -> pure ()

-- | Scroll a rectangle of the content into view. The rectangle is in content
-- coordinates: the origin is where the content starts, which is where the
-- viewport shows it at offset @0@.
scrollRectIntoView :: Context -> WidgetId -> Rect -> ScrollAlign -> ScrollBehavior -> IO ()
scrollRectIntoView ctx wid (Rect rx ry rw rh) align = scrollToward ctx wid $ \m -> do
  let Rect _ _ vw vh = scrollViewport m
      V2 ox oy = scrollOffset m
  pure (V2 (alignAxis align vw rx rw ox) (alignAxis align vh ry rh oy))

-- | Target offset along one axis for a content span @(start, size)@ in a
-- viewport of @viewSize@.
alignAxis :: ScrollAlign -> Float -> Float -> Float -> Float -> Float
alignAxis align viewSize start size cur =
  case align of
    ScrollStart -> start
    ScrollEnd -> start + size - viewSize
    ScrollCenter -> start + (size - viewSize) / 2
    ScrollNearest
      | start < cur -> start
      | start + size > cur + viewSize -> min start (start + size - viewSize)
      | otherwise -> cur

-- | Hold an offset inside @0@ and the scroller's range on each axis.
{-# INLINE clampScrollOffset #-}
clampScrollOffset :: V2 -> V2 -> V2
clampScrollOffset (V2 mx my) (V2 x y) = V2 (clamp 0 mx x) (clamp 0 my y)

-- | Zero the inactive axis of a 1D scroller. Linked table panes share
-- cross-axis slots, so a vertical scroller can have a non-zero horizontal
-- offset in the store that its own glide will never move.
{-# INLINE projectAxes #-}
projectAxes :: ScrollAxes -> V2 -> V2
projectAxes axes (V2 x y) =
  case axes of
    ScrollAxisY -> V2 0 y
    ScrollAxisX -> V2 x 0
    ScrollAxisXY -> V2 x y

-- | Move the scroller to the offset computed by @pick@ from its metrics,
-- clamped to its range. No-op before the first layout pass.
scrollToward :: Context -> WidgetId -> (ScrollMetrics -> IO V2) -> ScrollBehavior -> IO ()
scrollToward ctx wid pick behavior = do
  mMetrics <- readScrollMetrics ctx wid
  forM_ mMetrics $ \m -> do
    target <- pick m
    applyScrollTarget ctx wid (scrollAxes m) (clampScrollOffset (scrollRange m) target) behavior

-- =============================================================================
-- Glide
-- =============================================================================

-- | Whether @smooth@ is a positive finite settling time in seconds.
{-# INLINE hasSmoothTime #-}
hasSmoothTime :: Float -> Bool
hasSmoothTime smooth = smooth > 0 && not (isInfinite smooth)

-- | Window (seconds) after a fractional wheel delta during which whole deltas
-- are still treated as part of a precise trackpad stream rather than discrete
-- mouse-wheel notches.
preciseWheelWindow :: Double
preciseWheelWindow = 0.15

-- | Whether a wheel delta carries a fractional component (emitted by trackpads
-- and precision touchpads, unlike notched scroll wheels).
isFractionalWheel :: V2 -> Bool
isFractionalWheel (V2 x y) = not (isWhole x && isWhole y)
  where
    isWhole v = not (abs v < 1e6) || abs (v - fromIntegral (round v :: Int)) < 1e-3

-- | Classify a non-zero wheel delta as precise (trackpad / precision touchpad)
-- or discrete (notched mouse wheel), updating the context's recent-precise
-- window. When smooth scrolling is off ('scrollSmoothTime' <= 0), skips the
-- clock read and answers 'True'.
noteWheelPrecise :: Context -> V2 -> IO Bool
noteWheelPrecise ctx delta = do
  st <- readIORef (ctxScrollState ctx)
  if not (hasSmoothTime (scrollSmoothTime (ssTuning st)))
    then pure True
    else do
      now <- getMonotonicTime
      if isFractionalWheel delta
        then do
          writeIORef (ctxScrollState ctx) $! st {ssPreciseAt = now}
          pure True
        else
          pure (ssPreciseAt st > 0 && now - ssPreciseAt st < preciseWheelWindow)

-- | Move a scroller to a clamped window-axis target, starting or retargeting a
-- smooth critically-damped spring glide when @behavior@ is 'ScrollSmooth' and
-- 'scrollSmoothTime' is positive. Retargeting a glide in flight preserves its
-- continuous position and velocity so rapid flicks and reversals stay C1-smooth.
applyScrollTarget :: Context -> WidgetId -> ScrollAxes -> V2 -> ScrollBehavior -> IO ()
applyScrollTarget ctx wid axes target0 behavior = do
  st <- readIORef (ctxScrollState ctx)
  rawCur <- storedScrollOffsetIn ctx wid axes
  let key = intKey wid
      target = projectAxes axes target0
      instant = behavior == ScrollInstant || not (hasSmoothTime (scrollSmoothTime (ssTuning st)))
  if instant
    then setScrollOffsetIn ctx wid axes target
    else case IM.lookup key (ssGlides st) of
      Just g ->
        writeIORef (ctxScrollState ctx) $!
          st
            { ssGlides =
                IM.insert
                  key
                  g
                    { sgPos = projectAxes axes (sgPos g)
                    , sgVel = projectAxes axes (sgVel g)
                    , sgTarget = target
                    , sgAxes = axes
                    }
                  (ssGlides st)
            }
      Nothing ->
        let start = projectAxes axes rawCur
         in if nearOffset start target
              then setScrollOffsetIn ctx wid axes target
              else
                writeIORef (ctxScrollState ctx) $!
                  st {ssGlides = IM.insert key (ScrollGlide wid start (V2 0 0) target axes) (ssGlides st)}

-- | Where the scroller is headed: the glide's target if one is in flight, and
-- @fallback@ (normally the current offset) if not. Deltas add onto this so
-- that notches arriving mid-glide are not swallowed.
scrollTargetOffset :: Context -> WidgetId -> V2 -> IO V2
scrollTargetOffset ctx wid fallback = do
  st <- readIORef (ctxScrollState ctx)
  pure (maybe fallback sgTarget (IM.lookup (intKey wid) (ssGlides st)))

-- | Whether a smooth-scroll target is pending for this widget.
scrollGliding :: Context -> WidgetId -> IO Bool
scrollGliding ctx wid =
  IM.member (intKey wid) . ssGlides <$> readIORef (ctxScrollState ctx)

-- | Clamp an active glide's target and continuous position to a newly measured
-- range. Without this, shrinking the content mid-glide (e.g. filtering a list)
-- leaves the glide coasting past the new end.
clampScrollGlide :: Context -> WidgetId -> V2 -> IO ()
clampScrollGlide ctx wid range = modifyGlides ctx (IM.adjust clampGlide (intKey wid))
  where
    clampGlide g =
      let axes = sgAxes g
          target' = projectAxes axes (clampScrollOffset range (sgTarget g))
          V2 px py = sgPos g
          V2 vx vy = sgVel g
          V2 rx ry = projectAxes axes range
          (px', vx') = clampPos px vx rx
          (py', vy') = clampPos py vy ry
       in g {sgPos = V2 px' py', sgVel = V2 vx' vy', sgTarget = target'}
    clampPos p v hi
      | hi <= 0 = (0, 0)
      | p < 0 = (0, max 0 v)
      | p > hi = (hi, min 0 v)
      | otherwise = (p, v)

-- | Cancel any active smooth-scroll glide for @wid@.
cancelScrollGlide :: Context -> WidgetId -> IO ()
cancelScrollGlide ctx wid = modifyGlides ctx (IM.delete (intKey wid))

modifyGlides :: Context -> (IM.IntMap ScrollGlide -> IM.IntMap ScrollGlide) -> IO ()
modifyGlides ctx f =
  modifyIORef' (ctxScrollState ctx) $ \st ->
    if IM.null (ssGlides st) then st else st {ssGlides = f (ssGlides st)}

-- | Advance every glide by @dt@ seconds using an analytical critically-damped
-- spring whose 95% settling time from rest is 'scrollSmoothTime'
-- (@(1 + wT) * exp (-wT) = 0.05@ at @wT = 4.74386@). Unconditionally stable
-- for any @dt@, zero overshoot from rest, C1-smooth velocity across retargets,
-- and settles within a quarter physical pixel so idle animations stop cleanly.
stepScrollGlides :: Context -> Float -> IO ()
stepScrollGlides ctx dt = do
  st <- readIORef (ctxScrollState ctx)
  unless (IM.null (ssGlides st)) $ do
    scale <- Draw.getDrawSnapScale (ctxDrawArena ctx)
    store <- getStore ctx
    let smooth = scrollSmoothTime (ssTuning st)
        posEps = 0.25 / (if scale > 1 then scale else 1)
    live <- IM.traverseMaybeWithKey (const (stepGlide ctx store smooth dt posEps)) (ssGlides st)
    modifyIORef' (ctxScrollState ctx) $ \s -> s {ssGlides = live}

-- | Natural frequency times settling time for a critically-damped spring to
-- cover 95% of its distance from rest: @(1 + 4.74386) * exp (-4.74386) = 0.05@.
springSettlingOmega :: Float
springSettlingOmega = 4.74386

-- | Integrate one glide step and drop it once both axes have settled.
stepGlide :: Context -> WidgetStore -> Float -> Float -> Float -> ScrollGlide -> IO (Maybe ScrollGlide)
stepGlide ctx store smooth dt posEps (ScrollGlide wid pos vel target axes)
  | not (hasSmoothTime smooth) || not (dt > 0) || isInfinite dt = do
      writeScrollOffsetIn ctx wid axes target
      pure Nothing
  | otherwise = do
      let mRange = lookupSpec slotScrollRange (intKey wid) store
          (px', vx', doneX) = stepAxis (v2X pos) (v2X vel) (v2X target) (v2X <$> mRange)
          (py', vy', doneY) = stepAxis (v2Y pos) (v2Y vel) (v2Y target) (v2Y <$> mRange)
          next = V2 px' py'
          nextVel = V2 vx' vy'
      writeScrollOffsetIn ctx wid axes next
      pure (if doneX && doneY then Nothing else Just (ScrollGlide wid next nextVel target axes))
  where
    omega = springSettlingOmega / smooth
    wt = omega * dt
    e = exp (negate wt)
    velEps = 1.0
    stepAxis c v t0 mMax
      | wt > 40 = (t, 0, True)
      | otherwise =
          let d = c - t
              b = v + omega * d
              d' = e * (d + b * dt)
              v0 = e * (v - omega * b * dt)
              p0 = t + d'
              (p1, v1)
                | Just hi <- mMax, hi <= 0 = (0, 0)
                | p0 < 0 = (0, max 0 v0)
                | Just hi <- mMax, p0 > hi = (hi, min 0 v0)
                | otherwise = (p0, v0)
           in if abs (p1 - t) <= posEps && abs v1 <= velEps
                then (t, 0, True)
                else (p1, v1, False)
      where
        t = maybe (max 0 t0) (\hi -> clamp 0 (max 0 hi) t0) mMax

nearOffset :: V2 -> V2 -> Bool
nearOffset (V2 ax ay) (V2 bx by) = abs (ax - bx) <= 0.01 && abs (ay - by) <= 0.01
