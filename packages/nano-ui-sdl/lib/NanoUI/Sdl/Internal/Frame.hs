{-# LANGUAGE CPP #-}

-- | How much of the desktop's own decoration a window keeps, and the frame
-- and shadow that go under a window that draws its own title bar.
--
-- A borderless window on Windows is a popup with no non-client frame, so the
-- desktop draws no drop shadow under it and provides no outer resize border;
-- without a native frame, a resizable window has to reserve part of its own
-- client area for resize hit testing.
--
-- 'DecorationsFrame' restores both: on Windows it keeps the native sizing
-- frame outside the client area (invisible, outside the visible window, and
-- used by the window manager for edge resizing) together with the native drop
-- shadow, expanding the outer window rectangle so the client area keeps its
-- requested size.
--
-- On macOS, a raw @SDL_WINDOW_BORDERLESS@ window drops
-- @NSWindowStyleMaskTitled@ and @NSWindowStyleMaskClosable@, so AppKit reports
-- @AXSubrole = AXUnknown@ and omits @AXFullScreenButton@, causing tiling
-- window managers such as AeroSpace to treat it as an unmanaged popup or
-- floating dialog. 'DecorationsFrame' instead keeps a titled @NSWindow@ with
-- @NSWindowStyleMaskFullSizeContentView@, a transparent title bar, and hidden
-- title text, traffic lights, and title-bar container (while leaving the
-- buttons enabled in Accessibility), and suppresses AppKit's rounded corner
-- mask so the window keeps square corners alongside @AXStandardWindow@,
-- @AXFullScreenButton@, native edge resizing, and shadow.
--
-- The platform frame helpers live in @cbits\/nano_ui_frame.c@ rather than
-- here: Windows calls the window procedure from inside @SetWindowPos@,
-- @DefWindowProc@ and the modal loop a border drag runs in, where a Haskell
-- callback would re-enter the runtime from an active foreign call, and macOS
-- styles the @NSWindow@ through the Objective-C runtime.
--
-- Elsewhere the compositor decides: the frame and the shadow do nothing, and
-- a window with less than 'DecorationsFull' is a borderless one.
module NanoUI.Sdl.Internal.Frame
  ( WindowDecorations (..)
  , decorationsBorderless
  , installWin32ResizeHook
  , installWin32LiveResizeCb
  , watchWindowResizes
  , windowInSizeMove
  , applyDecorations
  , refreshNativeFrame
  , applyMacosDefaults
  , installScrollHook
  , removeScrollHook
  , takeScrollMeta
  , framedWindow
  , applyWindowShadow
  , nativeFrameOutset
  , hasFlag
  ) where

import Control.Exception (onException)
import Control.Monad (void, when)
import Data.Bits (zeroBits, (.&.))
import Data.Word (Word32, Word64)
import Foreign.C.Types (CFloat (..), CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import NanoUI (unlessM)
import NanoUI.Backend (ScrollPhase (..), ScrollSource (..))
import NanoUI.Sdl.Internal.D3D11 (d3d11IsOversized)
import NanoUI.Sdl.Internal.Display (ResizeWatches, watchResizes)
import SDL3.Sys.Bindgen.Video (SDL_Window, SDL_WindowFlags)
import SDL3.Sys.Video qualified as SDL

#if defined(mingw32_HOST_OS)
import Control.Exception (SomeException)
import Control.Exception qualified as E
import Data.ByteString qualified as BS
import Data.Int (Int32)
import Data.IORef (readIORef, writeIORef)
import Data.Maybe (isNothing)
import Foreign.Marshal.Array (withArray)
import Foreign.Marshal.Utils (fromBool, with)
import Foreign.Ptr (FunPtr, castPtr, freeHaskellFunPtr, nullFunPtr)
import NanoUI (whenM)
import NanoUI.Runner (tryWithDrawingLock)
import NanoUI.Sdl.Internal.Display (ResizeWatches (..), outPair)
import SDL3.Sys.Bindgen.Runtime.PtrConst qualified as PtrConst
import SDL3.Sys.Bindgen.Video (sDL_PROP_WINDOW_WIN32_HWND_POINTER)
import SDL3.Sys.Properties (getPointerProperty)
#elif defined(darwin_HOST_OS)
import Foreign.Marshal.Utils (fromBool)
#endif

-- | How much of the desktop's own decoration a window keeps.
data WindowDecorations
  = DecorationsFull
  -- ^ The desktop's title bar and frame: an ordinary window.
  | DecorationsFrame
  -- ^ The desktop's frame without its title bar, for a view that draws its
  -- own ('NanoUI.Backend.Sdl.windowCaption'). On Windows the frame is never
  -- drawn and takes nothing from the view: it lies outside the window you
  -- can see, it is what the desktop resizes the window by, and it carries
  -- the desktop's drop shadow. The window is made that much larger, so
  -- 'NanoUI.wsSize' is still the size of the view. A
  -- window that cannot be resized, or is fullscreen, has no use for the
  -- edges and is given only the shadow. On macOS this keeps a titled
  -- @NSWindow@ with @NSWindowStyleMaskFullSizeContentView@ and hides the
  -- native title bar and traffic lights so the view fills the window with
  -- square corners while AppKit retains standard window accessibility
  -- (@AXStandardWindow@ and @AXFullScreenButton@), native edge resizing, and
  -- shadow. Elsewhere this
  -- is a borderless window, and the compositor decides about the shadow.
  | DecorationsNone
  -- ^ Nothing of the desktop's: no title bar, no frame and no shadow.
  -- 'NanoUI.Backend.Sdl.setWindowShadow' puts the desktop's shadow under it
  -- on Windows.
  deriving (Eq, Show)

-- | Whether SDL itself should treat a window with these decorations as
-- borderless (@SDL_WINDOW_BORDERLESS@). On macOS, 'DecorationsFrame' keeps a
-- titled @NSWindow@ with @NSWindowStyleMaskFullSizeContentView@ so AppKit
-- retains standard window accessibility and resizing; only 'DecorationsNone'
-- passes @SDL_WINDOW_BORDERLESS@.
decorationsBorderless :: WindowDecorations -> Bool
#if defined(darwin_HOST_OS)
decorationsBorderless = (== DecorationsNone)
#else
decorationsBorderless = (/= DecorationsFull)
#endif

-- | Give a window the decorations asked for, from whatever it had before.
--
-- Safe calls only: turning the border on and off and putting the frame on
-- and off all run the window's procedure before they return.
applyDecorations :: Ptr SDL_Window -> WindowDecorations -> IO ()
applyDecorations win decorations = do
#if defined(darwin_HOST_OS)
  when (decorations /= DecorationsFrame) (applyNativeFrame win False)
  void (SDL.setWindowBorderedSafe win (not (decorationsBorderless decorations)))
  when (decorations == DecorationsFrame) (applyNativeFrame win True)
#else
  -- Take off what an earlier call put on, so that any of these can follow
  -- any other.
  applyNativeFrame win False
  applyWindowShadow win False
  void (SDL.setWindowBorderedSafe win (not (decorationsBorderless decorations)))
  when (decorations == DecorationsFrame) $ do
    framed <- framedWindow <$> SDL.getWindowFlags win
    -- When the native sizing frame is enabled it already carries the DWM
    -- shadow, and calling DwmExtendFrameIntoClientArea on top of it would
    -- extend the frame over the top pixel row of the client area.
    if framed then applyNativeFrame win True else applyWindowShadow win True
#endif

-- | Whether 'DecorationsFrame' gives a window with these flags the desktop's
-- sizing frame, rather than only its shadow. A non-resizable or fullscreen
-- window should not have an outer sizing frame that intercepts clicks
-- outside the window.
framedWindow :: SDL_WindowFlags -> Bool
framedWindow flags = hasFlag SDL.SDL_WINDOW_RESIZABLE flags && not (hasFlag SDL.SDL_WINDOW_FULLSCREEN flags)

-- | Whether window flags include a flag.
hasFlag :: SDL_WindowFlags -> SDL_WindowFlags -> Bool
hasFlag bit flags = flags .&. bit /= zeroBits

-- | Put the desktop's own frame back under a borderless window, or take it
-- away again.
--
-- On Windows, the frame stays where the desktop puts it, the same width in on
-- every side, around the outside of the window you can see. Nothing of it is
-- drawn and nothing of the view gives way to it: the window is made that much
-- larger instead, so the view keeps the size it was asked for. What the frame
-- is for is the edges -- the desktop resizes the window by them, from outside
-- the view, the way it does for every window with a title bar of its own.
--
-- It is also what keeps the desktop's rounded corners off the view. The
-- corners the desktop rounds and smooths are the window's, and with the
-- frame between them and the view, the only thing at the view's own corners
-- is the border it draws there itself.
--
-- On macOS, this toggles @NSWindowStyleMaskFullSizeContentView@, hides or
-- restores the native title bar, traffic-light buttons, and title-bar
-- container, and suppresses or restores AppKit's rounded window corner mask
-- while keeping the content size unchanged.
applyNativeFrame :: Ptr SDL_Window -> Bool -> IO ()

-- | Re-assert the native frame state when active. On macOS 15+, updating the
-- window title can unhide the native title bar view, and leaving fullscreen
-- lets SDL rebuild @styleMask@ without @NSWindowStyleMaskFullSizeContentView@.
-- No-op on other platforms and when 'DecorationsFrame' is not active.
refreshNativeFrame :: Ptr SDL_Window -> IO ()

-- | Register macOS user defaults for held-key repeat
-- (@ApplePressAndHoldEnabled@) and trackpad scroll momentum
-- (@AppleMomentumScrollSupported@) according to the active SDL hints. Covers
-- SDL versions before @SDL_HINT_MAC_PRESS_AND_HOLD@ (3.4) and non-nib binaries
-- where SDL's startup delegate does not run @registerUserDefaults@. No-op on
-- other platforms.
applyMacosDefaults :: IO ()

-- | Install the native SDL scroll-metadata event watch (Windows and macOS).
-- No-op on other platforms.
installScrollHook :: IO ()
installScrollHook = nanoUiInstallScrollHook

-- | Remove the native SDL scroll-metadata event watch and clear any buffered
-- metadata.
removeScrollHook :: IO ()
removeScrollHook = nanoUiRemoveScrollHook

-- | Pop native scroll device and gesture-phase metadata captured for an
-- @SDL_EVENT_MOUSE_WHEEL@ with the given SDL timestamp, window ID, and raw
-- SDL wheel deltas @(x, y)@, or 'Nothing' if no native metadata matched.
takeScrollMeta :: Word64 -> Word32 -> CFloat -> CFloat -> IO (Maybe (ScrollSource, ScrollPhase))
takeScrollMeta ts winId rawX rawY =
  alloca $ \pSrc ->
    alloca $ \pPhase -> do
      found <- nanoUiTakeScrollMeta ts winId rawX rawY pSrc pPhase
      if found == 0
        then pure Nothing
        else do
          srcCode <- peek pSrc
          phaseCode <- peek pPhase
          let phase = case phaseCode of
                1 -> ScrollPhaseBegan
                2 -> ScrollPhaseChanged
                3 -> ScrollPhaseEnded
                4 -> ScrollPhaseMomentum
                _ -> ScrollPhaseNone
          pure $ case srcCode of
            1 -> Just (ScrollMouse, phase)
            2 -> Just (ScrollTrackpad, phase)
            _ -> Nothing

-- | Safe, not unsafe: SDL acquires its event-watch lock while installing or
-- removing watches, under which Haskell resize watches may run.
foreign import ccall safe "nano_ui_install_scroll_hook"
  nanoUiInstallScrollHook :: IO ()

foreign import ccall safe "nano_ui_remove_scroll_hook"
  nanoUiRemoveScrollHook :: IO ()

foreign import ccall unsafe "nano_ui_take_scroll_meta"
  nanoUiTakeScrollMeta :: Word64 -> Word32 -> CFloat -> CFloat -> Ptr CInt -> Ptr CInt -> IO CInt

-- | Put the desktop's shadow under a window, or take it away again.
applyWindowShadow :: Ptr SDL_Window -> Bool -> IO ()

-- | Install the Win32 subclass that suppresses stale BitBlt copies and
-- background erasure during resize drags and tracks Win32's modal size/move
-- loop. No-op on other platforms.
installWin32ResizeHook :: Ptr SDL_Window -> IO ()

-- | Register a vblank-paced live-resize callback invoked from Win32
-- @WM_PAINT@, on-demand @DwmFlush@ ticks, and @WM_EXITSIZEMOVE@ with whether
-- the modal drag is still active. Returns the cleanup action. Runs under the
-- session's 'ResizeWatches' drawing lock and captures exceptions for
-- 'NanoUI.Sdl.Internal.Display.rethrowResizeFailure'. No-op on other platforms.
installWin32LiveResizeCb :: ResizeWatches -> Ptr SDL_Window -> (Bool -> IO ()) -> IO (IO ())

-- | Watch resizes on @win@, returning the cleanup action. On Windows Direct3D
-- 11 + DirectComposition, modal border drags route through the vblank-paced
-- @WM_PAINT@ / @DwmFlush@ handler while non-modal resizes (maximize, snap,
-- programmatic resize) stay on SDL's watch. The callback's 'Bool' is 'True' on
-- @WM_EXITSIZEMOVE@ when the swapchain grew into a live-drag bucket and needs
-- one exact-size frame to compact back to client dimensions.
watchWindowResizes :: ResizeWatches -> Ptr SDL_Window -> Ptr () -> (Bool -> IO ()) -> IO (IO ())
watchWindowResizes rws win d3d onResize
  | d3d == nullPtr = watchResizes rws win (onResize False)
  | otherwise = do
      unSdl <- watchResizes rws win (unlessM (windowInSizeMove win) (onResize False))
      unWin32 <-
        installWin32LiveResizeCb rws win (\inDrag -> do
          compact <- if inDrag then pure False else (/= 0) <$> d3d11IsOversized d3d
          onResize compact
        )
          `onException` unSdl
      pure (unWin32 >> unSdl)

-- | Whether Win32's modal border-drag loop (@WM_ENTERSIZEMOVE@ ..
-- @WM_EXITSIZEMOVE@) is currently active for the window. Always 'False' on
-- other platforms.
windowInSizeMove :: Ptr SDL_Window -> IO Bool

-- | How much larger than its view the desktop's frame makes a window, across
-- and down, in window coordinates: nothing for a window without the frame,
-- or one maximized or fullscreen. SDL sizes a borderless window as though
-- its client area were the whole of it, so a size asked of SDL adds this.
nativeFrameOutset :: Ptr SDL_Window -> IO (Int, Int)

#if defined(mingw32_HOST_OS)
installWin32ResizeHook win = withHwnd win () nanoUiInstallWin32ResizeHook

installWin32LiveResizeCb rws win onResize =
  withHwnd win (pure ()) $ \hwnd -> do
    fp <- mkLiveResizeCb $ \inDrag ->
      whenM (isNothing <$> readIORef (rwFailure rws)) $
        E.handle (\(e :: SomeException) -> writeIORef (rwFailure rws) (Just e)) $
          void (tryWithDrawingLock (rwDrawing rws) (onResize (inDrag /= 0)))
    nanoUiSetWin32LiveResizeCb hwnd fp
    pure (nanoUiSetWin32LiveResizeCb hwnd nullFunPtr >> freeHaskellFunPtr fp)

windowInSizeMove win = withHwnd win False (fmap (/= 0) . nanoUiWindowInSizeMove)

refreshNativeFrame _ = pure ()

applyMacosDefaults = pure ()

applyNativeFrame win on =
  withHwnd win () $ \hwnd -> do
    nanoUiSetNativeFrame hwnd (fromBool on)
    -- The desktop draws a line of its own around a window that has a frame,
    -- and along the top, where the client area reaches the edge of the
    -- window, it falls on the view's first row. The view draws its own
    -- border there, so the desktop's is taken off.
    setWindowWord hwnd dwmwaBorderColor (if on then dwmwaColorNone else dwmwaColorDefault)
    -- And it rounds the window's corners. Those corners are the frame's, not
    -- the view's -- the view is held a frame's width inside them, so its own
    -- corners are square whatever the desktop does there, and a rounding
    -- that only shapes the shadow leaves the shadow round a window that is
    -- not. Square, the shadow follows the window it belongs to, and the
    -- corners are the view's to draw.
    setWindowWord hwnd dwmwaCornerPreference (if on then dwmwcpDoNotRound else dwmwcpDefault)

applyWindowShadow win on =
  withHwnd win () $ \hwnd -> do
    -- DWM hangs the shadow off the non-client area, which a popup window is
    -- not rendered with unless it is asked for. Off goes back to what the
    -- window's style says rather than to never, which would take the shadow
    -- and border from a window that has a frame of its own.
    setWindowWord hwnd dwmwaNcRenderingPolicy (if on then dwmncrpEnabled else dwmncrpUseWindowStyle)
    -- A frame extended into the client area is what makes DWM treat the
    -- window as one that has a frame at all. One pixel along the top is the
    -- least that does, and the view paints over it.
    withArray (if on then [0, 0, 1, 0] else [0, 0, 0, 0]) (void . dwmExtendFrameIntoClientArea hwnd)

nativeFrameOutset win =
  withHwnd win (0, 0) $ \hwnd -> do
    ((), across, down) <- outPair (nanoUiNativeFrameOutset hwnd)
    pure (fromIntegral across, fromIntegral down)

foreign import ccall safe "nano_ui_install_win32_resize_hook"
  nanoUiInstallWin32ResizeHook :: Ptr () -> IO ()

foreign import ccall "wrapper"
  mkLiveResizeCb :: (CInt -> IO ()) -> IO (FunPtr (CInt -> IO ()))

foreign import ccall safe "nano_ui_set_win32_live_resize_cb"
  nanoUiSetWin32LiveResizeCb :: Ptr () -> FunPtr (CInt -> IO ()) -> IO ()

foreign import ccall unsafe "nano_ui_window_in_sizemove"
  nanoUiWindowInSizeMove :: Ptr () -> IO CInt

-- | Safe, not unsafe: this one puts the window procedure on and takes it off
-- again, and Windows dispatches messages from inside both.
foreign import ccall safe "nano_ui_set_native_frame"
  nanoUiSetNativeFrame :: Ptr () -> CInt -> IO ()

foreign import ccall unsafe "nano_ui_native_frame_outset"
  nanoUiNativeFrameOutset :: Ptr () -> Ptr CInt -> Ptr CInt -> IO ()

-- | Run an action on the window's @HWND@, or answer @none@ for a window that
-- has none.
withHwnd :: Ptr SDL_Window -> a -> (Ptr () -> IO a) -> IO a
withHwnd win none act = do
  props <- SDL.getWindowProperties win
  hwnd <- BS.useAsCString sDL_PROP_WINDOW_WIN32_HWND_POINTER $ \name ->
    getPointerProperty props (PtrConst.unsafeFromPtr name) nullPtr
  if hwnd == nullPtr then pure none else act (castPtr hwnd)

-- | Set a @DWORD@ DWM window attribute. @DWMWA_BORDER_COLOR@ and
-- @DWMWA_WINDOW_CORNER_PREFERENCE@ require Windows 11; older Windows versions
-- ignore the call and return an error code, which is discarded.
setWindowWord :: Ptr () -> Word32 -> Word32 -> IO ()
setWindowWord hwnd attribute value =
  with value $ \p -> void (dwmSetWindowAttribute hwnd attribute (castPtr p) 4)

-- | @DWMWA_BORDER_COLOR@ and the colour that says to draw no border, and
-- @DWMWA_WINDOW_CORNER_PREFERENCE@ and the two roundings used here.
dwmwaBorderColor, dwmwaColorNone, dwmwaColorDefault :: Word32
dwmwaBorderColor = 34
dwmwaColorNone = 0xFFFFFFFE
dwmwaColorDefault = 0xFFFFFFFF

dwmwaCornerPreference, dwmwcpDefault, dwmwcpDoNotRound :: Word32
dwmwaCornerPreference = 33
dwmwcpDefault = 0
dwmwcpDoNotRound = 1

-- | The DWM calls are safe foreign calls: a frame or rendering-policy change
-- sends the window @WM_NCCALCSIZE@ and @WM_DWMNCRENDERINGCHANGED@ from inside
-- the call, and SDL's window procedure can run Haskell callbacks.
foreign import ccall safe "DwmExtendFrameIntoClientArea"
  dwmExtendFrameIntoClientArea :: Ptr () -> Ptr CInt -> IO Int32

foreign import ccall safe "DwmSetWindowAttribute"
  dwmSetWindowAttribute :: Ptr () -> Word32 -> Ptr () -> Word32 -> IO Int32

-- | @DWMWA_NCRENDERING_POLICY@, and the two policies it is set to here.
dwmwaNcRenderingPolicy :: Word32
dwmwaNcRenderingPolicy = 2

dwmncrpUseWindowStyle, dwmncrpEnabled :: Word32
dwmncrpUseWindowStyle = 0
dwmncrpEnabled = 2
#elif defined(darwin_HOST_OS)
installWin32ResizeHook _ = pure ()
installWin32LiveResizeCb _ _ _ = pure (pure ())
windowInSizeMove _ = pure False
applyNativeFrame win on = nanoUiSetMacosFrame win (fromBool on)
refreshNativeFrame = nanoUiRefreshMacosFrame
applyMacosDefaults = nanoUiApplyMacosDefaults
applyWindowShadow _ _ = pure ()
nativeFrameOutset _ = pure (0, 0)

-- | Safe, not unsafe: updating @styleMask@ or resizing the @NSWindow@ can
-- deliver Cocoa resize notifications into SDL's resize event watch (Haskell).
foreign import ccall safe "nano_ui_set_macos_frame"
  nanoUiSetMacosFrame :: Ptr SDL_Window -> CInt -> IO ()

foreign import ccall safe "nano_ui_refresh_macos_frame"
  nanoUiRefreshMacosFrame :: Ptr SDL_Window -> IO ()

foreign import ccall safe "nano_ui_apply_macos_defaults"
  nanoUiApplyMacosDefaults :: IO ()
#else
installWin32ResizeHook _ = pure ()
installWin32LiveResizeCb _ _ _ = pure (pure ())
windowInSizeMove _ = pure False
applyNativeFrame _ _ = pure ()
refreshNativeFrame _ = pure ()
applyMacosDefaults = pure ()
applyWindowShadow _ _ = pure ()
nativeFrameOutset _ = pure (0, 0)
#endif
