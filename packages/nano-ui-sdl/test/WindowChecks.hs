{-# LANGUAGE CPP #-}
{-# LANGUAGE PackageImports #-}

-- | Window options as SDL reports them, screenshots from retained and
-- continuous sessions, transparent-window alpha, and the session's opening
-- frames, resize-watch frames and render device resets.
module WindowChecks (windowChecks) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (IOException, onException, try)
import Control.Monad (replicateM_, unless, void, when)
import Data.Bits (zeroBits, (.&.))
import Data.ByteString qualified as BS
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, nub)
import Data.Maybe (fromJust, isNothing)
import Data.Primitive.SmallArray (smallArrayFromList)
import Data.String (fromString)
import Foreign.C.String (peekCString)
import Foreign.C.Types (CBool (..), CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (Storable, peek, poke)
#if defined(mingw32_HOST_OS)
import Data.Bits ((.|.), shiftL)
import Data.Int (Int64)
import Data.Word (Word32, Word64)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Storable (peekByteOff)
import SDL3.Sys.Bindgen.Video (sDL_PROP_WINDOW_WIN32_HWND_POINTER)
import SDL3.Sys.Properties (getPointerProperty)
import SDL3.Sys.Video (getWindowProperties)
#endif
import GHC.Clock (getMonotonicTime)
import NanoUI
import NanoUI.Backend (colorToWord32, emptyInput, runNanoUI, withTheme)
import NanoUI.Emit (emit)
import NanoUI.Sdl.Internal.DialogState qualified as Dialog
import NanoUI.Testing (Context, isDirty, newPixelContext)
import NanoUI.Testing.Assert (require, requireEq)
import NanoUI.Widgets.Custom (DrawOp (FillRect), drawing, drawingVersioned)
import SDL3.Sys.Blendmode qualified as Blend
import SDL3.Sys.Bindgen.Events
  ( SDL_MouseButtonEvent (SDL_MouseButtonEvent), SDL_QuitEvent (SDL_QuitEvent), SDL_RenderEvent (SDL_RenderEvent)
  , SDL_WindowEvent (SDL_WindowEvent)
  )
import SDL3.Sys.Bindgen.Events qualified as Events
import SDL3.Sys.Bindgen.Hints (sDL_HINT_MAC_PRESS_AND_HOLD, sDL_HINT_MAC_SCROLL_MOMENTUM)
import SDL3.Sys.Bindgen.Mouse (sDL_BUTTON_MIDDLE, sDL_BUTTON_X1)
import SDL3.Sys.Bindgen.Runtime.PtrConst qualified as PtrConst
import SDL3.Sys.Events (pushEventSafe)
import SDL3.Sys.Hints (getHintBoolean)
import SDL3.Sys.Render (setRenderVSyncSafe)
import SDL3.Sys.Video
  (getWindowFlags, getWindowMaximumSize, getWindowMinimumSize, getWindowOpacity, getWindowSize, getWindowTitle)
import SDL3.Sys.Video qualified as SDL
import System.Environment (lookupEnv)
import System.Timeout (timeout)
import "nano-ui-sdl" NanoUI.Backend.Sdl
import "nano-ui-sdl" NanoUI.Sdl.Internal.Window (sdlD3d11, sdlRenderer, sdlScaleRef, sdlUiScaleRef, sdlWindow, sdlTransparent)

foreign import ccall unsafe "nano_ui_d3d11_set_vsync"
  d3d11SetVsync :: Ptr () -> CInt -> IO ()

#if defined(mingw32_HOST_OS)
foreign import ccall unsafe "nano_ui_d3d11_swapchain_size"
  d3d11SwapchainSize :: Ptr () -> Ptr CInt -> Ptr CInt -> IO ()

foreign import ccall unsafe "nano_ui_d3d11_swapchain_capacity"
  d3d11SwapchainCapacity :: Ptr () -> Ptr CInt -> Ptr CInt -> IO ()

foreign import ccall safe "SendMessageW"
  winSendMessageW :: Ptr () -> Word32 -> Word64 -> Int64 -> IO Int64

foreign import ccall safe "SetWindowPos"
  winSetWindowPos :: Ptr () -> Ptr () -> CInt -> CInt -> CInt -> CInt -> Word32 -> IO CInt

foreign import ccall unsafe "GetWindowRect"
  winGetWindowRect :: Ptr () -> Ptr CInt -> IO CInt
#endif

-- | Run all checks. @gpu@ means a real display with a GPU renderer, which
-- adds checks the dummy driver cannot support: icon, opacity, position, and
-- custom blend modes for transparency.
windowChecks :: String -> Bool -> IO ()
windowChecks drivers gpu = do
  mapM_ (optionChecks gpu) [1, 2]
  mapM_ screenshotChecks [False, True]
  transparencyChecks gpu
  reducerEnvironmentCheck
  openingFramesCheck
  openingCloseCheck
  childWindowCheck
  childScaleCheck
  openingQuitChildCheck
  fakeVsyncCheck
  resizeFailureCheck
  resizeChecks
  d3d11LiveResizeCheck
  uiScaleNaNCheck
  macosHintsCheck
  dialogStateChecks
  putStrLn ("SDL window options, screenshots and transparency (" ++ drivers ++ "): ok")

-- | Small hidden window, bundled font, scale 1 (one layout unit per pixel).
options :: SdlOptions
options =
  defaultSdlOptions
    { sdlWindowSettings = defaultWindowSettings {wsMode = Hidden, wsSize = Size 200 100}
    , sdlAppFont = DefaultFont, sdlAppMonoFont = DefaultFont, sdlAppVsync = False, sdlAppUiScale = 1
    }

withWindow :: (WindowSettings -> WindowSettings) -> SdlOptions
withWindow f = options {sdlWindowSettings = f (sdlWindowSettings options)}

-- | A session with page and window colour @backdrop@.
session :: SdlOptions -> Color -> (Context -> SdlEnv -> IO a) -> IO a
session opts backdrop act = do
  ctx <- newPixelContext >>= (`withTheme` pageColor backdrop (windowColor backdrop defaultTheme))
  withSdl opts ctx act

-- | Draw one frame; @full@ forces a full repaint. Returns the view's result.
frame :: Context -> SdlEnv -> Bool -> NanoUI a -> IO a
frame ctx env full ui = do
  (ctx', inp) <- syncDisplay ctx env emptyInput {inputWindowSize = Size 200 100}
  out <- newIORef Nothing
  void (sdlDrawFrame ctx' (ui >>= liftIO . writeIORef out . Just) env inp full)
  maybe (fail "the view did not run") pure =<< readIORef out

-- | Draw a frame that requests a screenshot; fail unless exactly one arrives.
shoot :: String -> Context -> SdlEnv -> Bool -> NanoUI () -> IO Screenshot
shoot name ctx env full ui = do
  shots <- newIORef []
  frame ctx env full (requestScreenshot (\s -> modifyIORef' shots (s :)) >> ui)
  readIORef shots >>= \case
    [Just img] -> pure img
    [Nothing] -> fail (name ++ ": the screenshot could not be read back")
    other -> fail (name ++ ": one screenshot wanted, got " ++ show (length other))


-- A reducer view reaches its own session without being handed it, on every
-- pass including the follow-up frame after reducing a message. Once the
-- session closes, no view can reach it, and a dialog asked for outside one
-- fails instead of touching a window.
reducerEnvironmentCheck :: IO ()
reducerEnvironmentCheck = do
  observed <- newIORef []
  completed <- timeout 10000000 $
    runSdlAppReduce options (+) (0 :: Int) $ \model -> do
      live <- askSdlEnv
      title <- liftIO (traverse windowTitle live)
      liftIO (modifyIORef' observed ((model, title) :))
      if model == 0 then emit 1 else quit
  require "reducer terminates" (completed == Just ())
  seen <- readIORef observed
  require "reducer sees both models and its session's native title"
    (any ((== 0) . fst) seen && any ((== 1) . fst) seen && all ((== Just "nano-ui") . snd) seen)
  ctx <- newPixelContext
  (closed, dialog) <- runNanoUI ctx emptyInput $
    (,) <$> askSdlEnv <*> (pollFileDialogUi =<< askOpenFileDialog defaultFileDialogOptions)
  require "a closed session is out of reach" (isNothing closed)
  requireEq "a dialog outside a session fails" FileDialogFailed dialog

windowTitle :: SdlEnv -> IO String
windowTitle env = getWindowTitle (sdlWindow env) >>= peekCString . castPtr . PtrConst.unsafeToPtr

-- | Put an event on SDL's queue, as the desktop would.
push :: Storable e => e -> IO ()
push ev = alloca $ \p -> do
  poke (castPtr p) ev
  pushEventSafe p >>= require "SDL takes the event"

-- | A mouse button going down at (30, 40).
pushPress :: Integral b => b -> IO ()
pushPress b =
  push (SDL_MouseButtonEvent Events.SDL_EVENT_MOUSE_BUTTON_DOWN 0 0 0 1 (fromIntegral b) (CBool 1) 1 0 30 40)

-- | Count the view's passes: the first is 1.
countPass :: IORef Int -> NanoUI Int
countPass ref = liftIO (atomicModifyIORef' ref (\n -> (n + 1, n + 1)))

-- | The opening frames are drawn before the loop starts. A press taken while
-- the first draws is seen by one frame, not replayed by the next; one taken
-- while the second draws is seen too, not dropped. After a render device
-- reset, which empties every texture, the next frame repaints in full with
-- the textures made again, text included. A wake a second after each pass
-- draws a frame should the loop wait for input that never comes.
openingFramesCheck :: IO ()
openingFramesCheck = do
  passes <- newIORef 0
  seen <- newIORef []
  shots <- newIORef []
  redrawn <- newIORef False
  runSdlApp options $ do
    wakeAfter 1
    n <- countPass passes
    inp <- askInput
    label "Text after a reset"
    let shot = requestScreenshot (\s -> modifyIORef' shots (s :))
    liftIO $ modifyIORef' seen ([b | b <- [MouseMiddle, MouseBack], pressedIn b inp] ++)
    when (n == 1) $ liftIO (pushPress sDL_BUTTON_MIDDLE)
    when (n == 2) $ do
      shot
      liftIO (pushPress sDL_BUTTON_X1 >> push (SDL_RenderEvent Events.SDL_EVENT_RENDER_DEVICE_RESET 0 0 0))
    when (n == 3) $ shot >> liftIO (writeIORef redrawn (inputWindowRedraw inp)) >> quit
  readIORef seen >>= requireEq "presses during the opening frames, each seen once" [MouseBack, MouseMiddle]
  readIORef redrawn >>= require "a device reset repaints the window"
  readIORef shots >>= \case
    [Just after, Just before] -> do
      require "text before the reset" (length (nub (pixelsOf before)) > 1)
      require "text drawn from the remade textures" (after == before)
    other -> fail ("two screenshots wanted, got " ++ show (length other))

-- | A close request taken during the opening frames closes the window, as
-- one in the loop does.
openingCloseCheck :: IO ()
openingCloseCheck = do
  firstAt <- newIORef Nothing
  lost <- newIORef False
  runSdlApp options $ do
    wakeAfter 1
    now <- liftIO getMonotonicTime
    liftIO (readIORef firstAt) >>= \case
      Nothing -> liftIO $ do
        writeIORef firstAt (Just now)
        push (SDL_QuitEvent Events.SDL_EVENT_QUIT 0 0)
      Just t0 -> when (now > t0 + 0.5) $ liftIO (writeIORef lost True) >> quit
  readIORef lost >>= require "a close request during the opening frames closes the window" . not

-- | A view's 'nativeWindow' opens a window with a view of its own, which
-- keeps getting frames from its timed wakes. A 'Var' it writes reaches the
-- first window's view, and its close request writes 'False', which closes
-- it and shows in the first window at once, though nothing else wakes it (a
-- watchdog wakes it after five seconds, so a regression fails rather than
-- hangs).
childWindowCheck :: IO ()
childWindowCheck = do
  open <- newVar True
  shared <- newVar (0 :: Int)
  passes <- newIORef 0
  childPasses <- newIORef 0
  closedAt <- newIORef Nothing
  noticedAt <- newIORef Nothing
  seen <- newIORef []
  runSdlApp options $ do
    n <- countPass passes
    when (n == 1) $ askWake >>= \wake -> liftIO (void (forkIO (threadDelay 5000000 >> wake)))
    v <- readVar shared
    liftIO (modifyIORef' seen (v :))
    nativeWindow open (sdlWindowSettings options) {wsTitle = "second"} $ do
      wakeAfter 0.02
      m <- countPass childPasses
      when (m == 1) (writeVar shared 7)
      sent <- liftIO (readIORef closedAt)
      when (m >= 4 && isNothing sent) $ askSdlEnv >>= \live -> liftIO $ for_ live $ \env -> do
        getMonotonicTime >>= writeIORef closedAt . Just
        wid <- SDL.getWindowID (sdlWindow env)
        push (SDL_WindowEvent Events.SDL_EVENT_WINDOW_CLOSE_REQUESTED 0 0 wid 0 0)
    stillOpen <- readVar open
    when (n > 1 && not stillOpen) $ liftIO (getMonotonicTime >>= writeIORef noticedAt . Just)
    when (n > 1 && not stillOpen) quit
  readIORef childPasses >>= require "the second window runs its view" . (>= 4)
  readIORef seen >>= require "a Var the second window writes reaches the first" . elem 7
  readVarIO open >>= require "the close request writes False" . not
  lag <- (\a b -> (-) <$> b <*> a) <$> readIORef closedAt <*> readIORef noticedAt
  require "the first window shows the close at once" (maybe False (< 1) lag)

-- | A UI scale set from the second window's view is the session's: the
-- first window, which nothing else wakes, applies it at once (a watchdog
-- wakes it after five seconds, so a regression fails rather than hangs).
childScaleCheck :: IO ()
childScaleCheck = do
  open <- newVar True
  passes <- newIORef 0
  setAt <- newIORef Nothing
  seenAt <- newIORef Nothing
  runSdlApp options $ do
    n <- countPass passes
    when (n == 1) $ askWake >>= \wake -> liftIO (void (forkIO (threadDelay 5000000 >> wake)))
    scale <- askSdlEnv >>= liftIO . traverse (readIORef . sdlScaleRef)
    when (scale == Just 2) $ liftIO (getMonotonicTime >>= writeIORef seenAt . Just) >> quit
    nativeWindow open (sdlWindowSettings options) {wsTitle = "second"} $ do
      sent <- liftIO (readIORef setAt)
      when (isNothing sent) $ liftIO (getMonotonicTime >>= writeIORef setAt . Just) >> setSdlUiScale 2
  lag <- (\a b -> (-) <$> b <*> a) <$> readIORef setAt <*> readIORef seenAt
  require "a UI scale set in the second window reaches the first at once" (maybe False (< 1) lag)

-- | A window the opening frames open closes with the session when those
-- frames also take a close request: its view's background job is
-- cancelled, which closing the window does.
openingQuitChildCheck :: IO ()
openingQuitChildCheck = do
  open <- newVar True
  job <- newTask
  passes <- newIORef 0
  cancelled <- newIORef False
  runSdlApp options $ do
    n <- countPass passes
    when (n == 1) $ liftIO (push (SDL_QuitEvent Events.SDL_EVENT_QUIT 0 0))
    nativeWindow open (sdlWindowSettings options) {wsTitle = "second"} $
      void $ useTask job () (threadDelay 10000000 `onException` writeIORef cancelled True)
  readIORef cancelled >>= require "a window the opening frames opened closes on their close request"

-- | A driver may turn vsync off whatever the session asks, and then a
-- present returns at once (here the test turns it off behind the session's
-- back). After a few such presents the session paces an animation by time:
-- half a second of it draws about 30 frames at the dummy display's 60 Hz,
-- not as many as the loop can.
fakeVsyncCheck :: IO ()
fakeVsyncCheck = do
  passes <- newIORef 0
  started <- newIORef Nothing
  runSdlApp options {sdlAppVsync = True} $ do
    n <- countPass passes
    when (n == 1) $ askSdlEnv >>= liftIO . traverse_ (\env ->
      if sdlD3d11 env /= nullPtr
        then d3d11SetVsync (sdlD3d11 env) 0
        else void (setRenderVSyncSafe (sdlRenderer env) 0))
    now <- liftIO getMonotonicTime
    t0 <- liftIO $ readIORef started >>= maybe (now <$ writeIORef started (Just now)) pure
    keepAnimating =<< label' (fromString (show n))
    when (now - t0 > 0.5) quit
  n <- readIORef passes
  require ("an animation whose presents do not wait is paced by time: " ++ show n ++ " frames in half a second") (n < 150)

-- | A frame the resize watch draws (a live resize) that throws ends the
-- session with the exception, as a frame of the loop's own does, rather
-- than the process. The watch runs where SDL sends the event: here a thread
-- of the test's, which only the software renderer may draw from.
resizeFailureCheck :: IO ()
resizeFailureCheck = do
  software <- (== Just "software") <$> lookupEnv "SDL_RENDER_DRIVER"
  when software $ do
    passes <- newIORef 0
    outcome <- try $ runSdlApp options $ do
      wakeAfter 2
      n <- countPass passes
      width <- windowWidth
      when (width < 150) $ liftIO (ioError (userError "too narrow"))
      -- Once the loop waits, double the UI scale behind the session's back
      -- and send the event a resize would.
      live <- askSdlEnv
      when (n == 1) $ liftIO $ for_ live $ \env -> void $ forkIO $ do
        threadDelay 50000
        writeIORef (sdlUiScaleRef env) 2
        push (SDL_WindowEvent Events.SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED 0 0 0 200 100)
      -- The wake's frame: nothing drew the resize.
      when (n >= 3) quit
    require "the resize frame's exception leaves the session" $
      either (\(e :: IOException) -> "too narrow" `isInfixOf` show e) (const False) outcome

-- | Resizing a retained window renders 1:1 pixels at the new dimensions
-- without clipping or stretching, and toggling 'DecorationsFrame' preserves
-- window sizing under the Win32 subclass.
resizeChecks :: IO ()
resizeChecks =
  session options (colorRGBA 12 34 56 255) $ \ctx env -> do
    let bar = rowWith (tight . fillW) (flex >> solidBox red)
    frame ctx env True bar
    void (SDL.setWindowSizeSafe (sdlWindow env) 300 140)
    void (SDL.syncWindowSafe (sdlWindow env))
    (ctx', inp) <- syncDisplay ctx env emptyInput
    void (sdlDrawFrame ctx' bar env inp True)
    img <- captureScreenshot env >>= maybe (fail "resizeChecks: screenshot missing") pure
    requireEq "resized screenshot dimensions" (300, 140) (rgbaWidth (screenshotPixels img), rgbaHeight (screenshotPixels img))
    requireEq "right-aligned box after resize" [200, 30, 60, 255] (pixelAt img 280 10)
    requireEq "backdrop left of box after resize" [12, 34, 56, 255] (pixelAt img 10 10)
    setWindowDecorations env DecorationsFrame
    setWindowDecorations env DecorationsFull

-- | On Windows Direct3D 11 + DirectComposition, verify that a modal resize drag
-- (@WM_ENTERSIZEMOVE@ .. @WM_EXITSIZEMOVE@) renders through the vblank-paced
-- live-resize handler without @watchResizes@ double-drawing, reuses a bucketed
-- swapchain capacity across consecutive drag steps with exact 1:1 pixel output,
-- compacts back to exact client dimensions on @WM_EXITSIZEMOVE@, and answers
-- custom title-bar @WM_NCHITTEST@ on the @WS_EX_NOREDIRECTIONBITMAP@ HWND.
d3d11LiveResizeCheck :: IO ()
#if defined(mingw32_HOST_OS)
d3d11LiveResizeCheck = do
  -- Skip when SDL_RENDER_DRIVER or dummy video is active (non-D3D11 runs).
  envDrv <- lookupEnv "SDL_RENDER_DRIVER"
  vidDrv <- lookupEnv "SDL_VIDEO_DRIVER"
  when (isNothing envDrv && vidDrv /= Just "dummy") $ do
    passes <- newIORef (0 :: Int)
    drawsAtNew <- newIORef (0 :: Int)
    drawsAfterStep1 <- newIORef (0 :: Int)
    htResult <- newIORef (0 :: Int64)
    capStep1 <- newIORef ((0, 0) :: (Int, Int))
    capStep2 <- newIORef ((0, 0) :: (Int, Int))
    swapAfterExit <- newIORef ((0, 0) :: (Int, Int))
    capAfterExit <- newIORef ((0, 0) :: (Int, Int))
    shots <- newIORef ([] :: [Maybe Screenshot])
    doneRef <- newIORef False
    let readPair :: (Ptr () -> Ptr CInt -> Ptr CInt -> IO ()) -> Ptr () -> IO (Int, Int)
        readPair fn d3d = alloca $ \pw -> alloca $ \ph -> do
          fn d3d pw ph
          (,) <$> (fromIntegral <$> peek pw) <*> (fromIntegral <$> peek ph)
        frameOpts =
          options
            { sdlWindowSettings = (sdlWindowSettings options) {wsResizable = True, wsSize = Size 200 100}
            , sdlWindowDecorations = DecorationsFrame
            }
    completed <- timeout 10000000 $
      runSdlApp frameOpts $ do
        n <- countPass passes
        setWindowChromeUi defaultWindowChrome {chromeDrag = [Rect 0 0 400 32]}
        rowWith (tight . fillW) (flex >> solidBox red)
        w <- windowWidth
        done <- liftIO (readIORef doneRef)
        when (not done && abs (w - 260) < 1) $
          liftIO $ modifyIORef' drawsAtNew (+ 1)
        when (not done && abs (w - 320) < 1) $ do
          prevShots <- liftIO (readIORef shots)
          when (null prevShots) $ requestScreenshot (\s -> modifyIORef' shots (s :))
        when (n == 1) $ do
          live <- askSdlEnv
          wake <- askWake
          liftIO $ for_ live $ \env -> when (sdlD3d11 env /= nullPtr) $ void $ forkIO $ do
            -- Wait for opening frames to settle and the loop to enter WaitEvent.
            threadDelay 80000
            props <- getWindowProperties (sdlWindow env)
            hwnd <- BS.useAsCString sDL_PROP_WINDOW_WIN32_HWND_POINTER $ \p ->
              getPointerProperty props (PtrConst.unsafeFromPtr p) nullPtr
            when (hwnd /= nullPtr) $ do
              allocaBytes 16 $ \rectPtr -> do
                okRect <- winGetWindowRect (castPtr hwnd) (castPtr rectPtr)
                when (okRect /= 0) $ do
                  left <- peekByteOff rectPtr 0 :: IO CInt
                  top <- peekByteOff rectPtr 4 :: IO CInt
                  right <- peekByteOff rectPtr 8 :: IO CInt
                  bottom <- peekByteOff rectPtr 12 :: IO CInt
                  let curOuterW = right - left
                      curOuterH = bottom - top
                      hitX = fromIntegral (left + curOuterW `div` 2) :: Word32
                      hitY = fromIntegral (top + 16) :: Word32
                      lparam = fromIntegral ((hitY `shiftL` 16) .|. (hitX .&. 0xFFFF)) :: Int64
                  ht <- winSendMessageW (castPtr hwnd) 0x0084 0 lparam -- WM_NCHITTEST
                  writeIORef htResult ht
                  -- Enter modal size/move: step 1 grows to 260x130, allocating
                  -- a coarse bucketed swapchain capacity.
                  void $ winSendMessageW (castPtr hwnd) 0x0231 0 0 -- WM_ENTERSIZEMOVE
                  void $ winSetWindowPos (castPtr hwnd) nullPtr 0 0 (curOuterW + 60) (curOuterH + 30) 0x0016
                  threadDelay 45000
                  readIORef drawsAtNew >>= writeIORef drawsAfterStep1
                  readPair d3d11SwapchainCapacity (sdlD3d11 env) >>= writeIORef capStep1
                  -- Step 2 grows to 320x160 inside the same bucket (no
                  -- ResizeBuffers reallocation) and captures a 1:1 screenshot.
                  void $ winSetWindowPos (castPtr hwnd) nullPtr 0 0 (curOuterW + 120) (curOuterH + 60) 0x0016
                  threadDelay 45000
                  readPair d3d11SwapchainCapacity (sdlD3d11 env) >>= writeIORef capStep2
                  -- Exit modal drag: swapchain compacts back to exact 320x160.
                  void $ winSendMessageW (castPtr hwnd) 0x0232 0 0 -- WM_EXITSIZEMOVE
              threadDelay 45000
            writeIORef doneRef True
            wake
        when done $ do
          live <- askSdlEnv
          liftIO $ for_ live $ \env -> when (sdlD3d11 env /= nullPtr) $ do
            readPair d3d11SwapchainSize (sdlD3d11 env) >>= writeIORef swapAfterExit
            readPair d3d11SwapchainCapacity (sdlD3d11 env) >>= writeIORef capAfterExit
          quit
    require "d3d11LiveResizeCheck completes" (completed == Just ())
    readIORef htResult >>= requireEq "WM_NCHITTEST on DecorationsFrame caption returns HTCAPTION" 2
    readIORef drawsAfterStep1 >>= \c -> require ("vblank-paced live resize renders step 1: got " ++ show c) (c >= 1)
    c1 <- readIORef capStep1
    c2 <- readIORef capStep2
    require ("mid-drag swapchain capacity is bucketed (>= 512): got " ++ show c1) (fst c1 >= 512 && snd c1 >= 512)
    requireEq "consecutive drag steps reuse swapchain capacity without ResizeBuffers" c1 c2
    readIORef swapAfterExit >>= requireEq "active swapchain viewport after WM_EXITSIZEMOVE" (320, 160)
    readIORef capAfterExit >>= requireEq "swapchain capacity compacts to exact size on WM_EXITSIZEMOVE" (320, 160)
    readIORef shots >>= \case
      [Just img] -> do
        requireEq "live-resize screenshot dimensions" (320, 160) (rgbaWidth (screenshotPixels img), rgbaHeight (screenshotPixels img))
        requireEq "right-aligned box drawn at exact 1:1 pixels on bucketed swapchain" [200, 30, 60, 255] (pixelAt img 300 10)
      other -> fail ("d3d11LiveResizeCheck: expected one screenshot, got " ++ show (length other))
#else
d3d11LiveResizeCheck = pure ()
#endif

-- | A UI scale that is not a number follows the display, as zero does, and
-- asking for it again asks for no frame.
uiScaleNaNCheck :: IO ()
uiScaleNaNCheck =
  session options (colorRGBA 0 0 0 255) $ \ctx env -> do
    replicateM_ 3 (frame ctx env True (setSdlUiScale (0 / 0)))
    isDirty ctx >>= require "asking again for a UI scale that is not a number asks for no frame" . not

-- | A file dialog's result: pending until it completes, delivered once,
-- and never revived by a late or abandoned callback.
dialogStateChecks :: IO ()
dialogStateChecks = do
  ref <- newIORef Dialog.FileDialogPending
  let complete = Dialog.completeResult ref
      chosen = Dialog.FileDialogSelected ["chosen.txt"]
  mapM_
    (\(name, act, want) -> act >> Dialog.takeResult ref >>= requireEq name want)
    [ ("a pending poll is repeatable", pure (), Dialog.FileDialogPending)
    , ("a second pending poll", pure (), Dialog.FileDialogPending)
    , ("completion delivered once", complete chosen, chosen)
    , ("completed handle consumed", pure (), Dialog.FileDialogUnknown)
    , ("a late callback cannot revive it", complete Dialog.FileDialogCancelled, Dialog.FileDialogUnknown)
    , ( "an abandoned callback is discarded"
      , writeIORef ref Dialog.FileDialogUnknown >> complete (Dialog.FileDialogSelected ["abandoned.txt"])
      , Dialog.FileDialogUnknown
      )
    ]


-- | Size limits (in layout units, so doubled in window coordinates at zoom
-- 2) at creation and from a view, title, scale, resize and mode. With @gpu@,
-- also opacity, icon and position.
optionChecks :: Bool -> Int -> IO ()
optionChecks gpu zoom =
  session
    (withWindow limits) {sdlAppUiScale = fromIntegral zoom}
    (colorRGBA 0 0 0 255)
    $ \ctx env -> do
      let after :: (Eq a, Show a) => String -> IO () -> IO a -> a -> IO ()
          after name act get want = act >> get >>= requireEq (name ++ " at zoom " ++ show zoom) want
          ui v = frame ctx env True (v >> label "window")
          pair get = alloca $ \pw -> alloca $ \ph -> do
            get (sdlWindow env) pw ph >>= require "SDL did not report a size of the window"
            (,) <$> (fromIntegral <$> peek pw) <*> (fromIntegral <$> peek ph)
          zoomed (w, h) = (zoom * w, zoom * h)
          minimal name act = after name act (pair getWindowMinimumSize) . zoomed
          maximal name act = after name act (pair getWindowMaximumSize) . zoomed
          flags = getWindowFlags (sdlWindow env)
          hidden = (\f -> f .&. SDL.SDL_WINDOW_HIDDEN /= zeroBits) <$> flags
          title = windowTitle env
          askedWindow = frame ctx env True askWindow
      minimal "minimum size at creation" (pure ()) (150, 80)
      maximal "maximum size at creation" (pure ()) (900, 700)
      minimal "minimum size from a view" (ui (setWindowMinSize (Just (Size 170 90)))) (170, 90)
      minimal "minimum size taken off from a view" (ui (setWindowMinSize Nothing)) (0, 0)
      maximal "maximum width alone from a view" (ui (setWindowMaxSize (Just (Size 600 0)))) (600, 0)
      after "the title from a view" (ui (setWindowTitle "renamed")) title "renamed"
      after "the scale a view reads" (pure ()) (winScale <$> askedWindow) (fromIntegral zoom)
      -- X11 resizes asynchronously; sync before reading the size.
      let size = SDL.syncWindowSafe (sdlWindow env) >> pair getWindowSize
      after "a resize from a view" (ui (resizeWindow (Size 300 150))) size (zoomed (300, 150))
      after "a hidden window" (pure ()) hidden True
      after "shown from a view" (ui (setWindowMode Windowed)) hidden False
      after "hidden from a view" (ui (setWindowMode Hidden)) hidden True
      when gpu $ do
        let opacity = round . (* 100) <$> getWindowOpacity (sdlWindow env) :: IO Int
            moved name act at = after name act (winPosition <$> askedWindow) (Just at)
        after "the opacity at creation" (pure ()) opacity 50
        after "the opacity from a view" (ui (setWindowOpacity 0.75)) opacity 75
        ui (setWindowIcon (fromJust (rgbaPixels 2 2 (BS.pack (concat (replicate 4 [200, 30, 60, 255]))))))
        moved "the position at creation" (pure ()) (30, 20)
        moved "the position from a view" (ui (moveWindow 60 70)) (60, 70)
  where
    limits w =
      w
        { wsMinSize = Just (Size 150 80), wsMaxSize = Just (Size 900 700), wsOpacity = 0.5
        , wsPosition = WindowPositionAt 30 20
        }

red :: Color
red = colorRGBA 200 30 60 255

-- | RGBA bytes of one screenshot pixel.
pixelAt :: Screenshot -> Int -> Int -> [Int]
pixelAt shot x y =
  [fromIntegral (BS.index (rgbaBytes img) ((y * rgbaWidth img + x) * 4 + c)) | c <- [0 .. 3]]
  where
    img = screenshotPixels shot

-- | Every pixel's RGBA bytes, row by row.
pixelsOf :: Screenshot -> [[Int]]
pixelsOf shot = [pixelAt shot x y | y <- [0 .. rgbaHeight img - 1], x <- [0 .. rgbaWidth img - 1]]
  where
    img = screenshotPixels shot

-- | Alphas of all pixels whose RGB matches the colour.
alphasOf :: Color -> Screenshot -> [Int]
alphasOf c shot = [p !! 3 | p <- pixelsOf shot, take 3 p == map fromIntegral [colorR c, colorG c, colorB c]]

-- | A 40x20 box, versioned by its colour so a colour change repaints it.
solidBox :: Color -> NanoUI ()
solidBox c =
  void (drawingVersioned (fromIntegral (colorToWord32 c)) (fixedWH 40 20) (\r -> smallArrayFromList [FillRect r c]))

-- | 'withSdl' sets macOS key-repeat and scroll-momentum hints at normal
-- priority (unless overridden in the environment).
macosHintsCheck :: IO ()
macosHintsCheck =
  session options (colorRGBA 0 0 0 255) $ \_ _ -> do
    envPah <- lookupEnv "SDL_MAC_PRESS_AND_HOLD"
    envMom <- lookupEnv "SDL_MAC_SCROLL_MOMENTUM"
    when (isNothing envPah) $ do
      pah <- BS.useAsCString sDL_HINT_MAC_PRESS_AND_HOLD (\p -> getHintBoolean (PtrConst.unsafeFromPtr p) True)
      require "withSdl disables macOS press-and-hold by default" (not pah)
    when (isNothing envMom) $ do
      mom <- BS.useAsCString sDL_HINT_MAC_SCROLL_MOMENTUM (\p -> getHintBoolean (PtrConst.unsafeFromPtr p) False)
      require "withSdl enables macOS scroll momentum by default" mom

-- | A screenshot is answered after its frame is drawn (a skipped frame
-- returns what is on screen), and answering requests another frame. In a
-- continuous session the frame is read before it is presented.
screenshotChecks :: Bool -> IO ()
screenshotChecks continuous =
  session options {sdlAppContinuous = continuous} (colorRGBA 12 34 56 255) $ \ctx env -> do
    let name s = (if continuous then "continuous: " else "retained: ") ++ s
    frame ctx env True (solidBox (colorRGBA 0 0 255 255))
    img <- shoot (name "a frame that repaints the box") ctx env False (solidBox red)
    let size = (rgbaWidth (screenshotPixels img), rgbaHeight (screenshotPixels img), screenshotScale img)
    requireEq (name "screenshot size") (200, 100, 1) size
    requireEq (name "the box's pixels") (replicate 800 255) (alphasOf red img)
    requireEq (name "the window's colour") [12, 34, 56, 255] (pixelAt img 199 99)
    isDirty ctx >>= require (name "an answered screenshot asks for another frame")
    unless continuous $ do
      captureScreenshot env >>= require (name "captureScreenshot reads the same frame") . (== Just img)
      skipped <- shoot (name "a skipped frame") ctx env False (solidBox red)
      require (name "a skipped frame's screenshot") (skipped == img)

-- | A transparent window keeps the window colour's alpha, a partial repaint
-- matches a full one, and a GPU renderer keeps the alpha where the window
-- colour is painted over itself.
transparencyChecks :: Bool -> IO ()
transparencyChecks gpu =
  session (withWindow (\w -> w {wsTransparent = True})) backdrop $ \ctx env -> do
    -- The software renderer lacks custom blend modes and draws as if opaque.
    let exact = maybe False ((/= Blend.SDL_BLENDMODE_BLEND) . fst) (sdlTransparent env)
        -- An opaque box, a translucent tinted box, and the window colour
        -- painted twice, as a page scroller paints over the backdrop.
        shot full tint = shoot "transparent" ctx env full . column $ do
          solidBox red
          solidBox tint
          when exact $ void $ drawing (fixedWH 60 20) $ \r -> smallArrayFromList (replicate 2 (FillRect r backdrop))
        keepsAlpha img = all (== 128) (alphasOf backdrop img)
    require "a transparent window has blend modes" (sdlTransparent env /= Nothing)
    when gpu $ require "a GPU renderer draws a transparent window with custom blend modes" exact
    first <- shot True (colorRGBA 0 200 0 100)
    requireEq "transparent: the window's colour" [10, 20, 30, 128] (pixelAt first 199 99)
    require "transparent: the backdrop keeps its alpha" (keepsAlpha first)
    requireEq "transparent: an opaque box stays opaque" (replicate 800 255) (alphasOf red first)
    -- Repainting only the translucent box must not blend over the old box
    -- or old backdrop.
    second <- shot False (colorRGBA 0 0 200 100)
    require "transparent: the change was drawn" (second /= first)
    full <- shot True (colorRGBA 0 0 200 100)
    require "transparent: a change comes out as a full repaint does" (full == second)
    require "transparent: the backdrop keeps its alpha after a change" (keepsAlpha second)
  where
    backdrop = colorRGBA 10 20 30 128
