{-# OPTIONS_HADDOCK not-home #-}

-- | Haskell FFI bindings and 64px-bucketed Tier 2 offscreen render target pool
-- for the native Windows Direct3D 11 + DirectComposition backend
-- (@cbits\/nano_ui_d3d11.c@). On non-Windows platforms the C functions are
-- no-op stubs returning null or zero.
module NanoUI.Sdl.Internal.D3D11
  ( d3dBlendNone
  , d3dBlendAlpha
  , d3dBlendPremul
  , d3dBlendTransparentDraw
  , d3d11CreateWindowAndRenderer
  , d3d11Destroy
  , d3d11DestroyWindow
  , d3d11HasShaders
  , d3d11OutputSize
  , d3d11SwapchainSize
  , d3d11SwapchainCapacity
  , d3d11IsOversized
  , d3d11Resize
  , d3d11ResizeLive
  , d3d11CreateTexture
  , d3d11DestroyTexture
  , d3d11UpdateTexture
  , d3d11SetTarget
  , d3d11GetTarget
  , d3d11SetBlend
  , d3d11GetBlend
  , d3d11Clear
  , d3d11BeginPass
  , d3d11EndPass
  , d3d11SetClip
  , d3d11SetOrigin
  , d3d11DrawPlain
  , d3d11DrawShader
  , d3d11CompositeEffect
  , d3d11BlitQuadPremul
  , d3d11CopyRetainToSwapchain
  , d3d11Present
  , d3d11ReadPixels
  , d3d11SetVsync
  , d3d11GetVsync
  , D3dTargetPool
  , newD3dTargetPool
  , destroyD3dTargetPool
  , acquireD3dTarget
  , releaseD3dTarget
  , lookupD3dTarget
  , bindD3dTarget
  ) where

import Control.Monad (forM_, when)
import Data.Bits (complement, (.&.))
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntMap.Strict qualified as IM
import Data.Word (Word64, Word8)
import Foreign.C.String (CString)
import Foreign.C.Types (CFloat (..), CInt (..))
import Foreign.Ptr (Ptr, nullPtr)
import SDL3.Sys.Bindgen.Stdinc (Uint64 (..))
import SDL3.Sys.Bindgen.Video (SDL_Window, SDL_WindowFlags (..))
import System.IO (hPutStrLn, stderr)

-- | Blend mode constants matching @NANO_D3D11_BLEND_*@ in @nano_ui_d3d11.h@.
d3dBlendNone, d3dBlendAlpha, d3dBlendPremul, d3dBlendTransparentDraw :: CInt
d3dBlendNone = 0
d3dBlendAlpha = 1
d3dBlendPremul = 2
d3dBlendTransparentDraw = 3

-- | Create a Win32 @WS_EX_NOREDIRECTIONBITMAP@ window wrapped as an
-- @SDL_Window@ and attach a triple-buffered Direct3D 11 + DirectComposition
-- renderer to it. Returns 'nullPtr' when unavailable (non-Windows, dummy video
-- driver, or missing D3D11/DirectComposition support).
d3d11CreateWindowAndRenderer ::
  CString ->
  CInt ->
  CInt ->
  SDL_WindowFlags ->
  CInt ->
  Ptr (Ptr SDL_Window) ->
  IO (Ptr ())
d3d11CreateWindowAndRenderer title w h (SDL_WindowFlags (Uint64 flags)) transparent outWin =
  c_d3d11CreateWindowAndRenderer title w h flags transparent outWin

-- | Pool of 64px-bucketed RGBA8 offscreen D3D11 render targets for Tier 2
-- subtree shader effects.
data D3dTargetSlot = D3dTargetSlot
  { dtsTex :: !(Ptr ())
  , dtsCapW :: !Int
  , dtsCapH :: !Int
  , dtsInUse :: !Bool
  }

-- | Offscreen Tier 2 target pool owned by a D3D11 'NanoUI.Sdl.Internal.Render.RenderBatch'.
newtype D3dTargetPool = D3dTargetPool (IORef (IM.IntMap D3dTargetSlot))

-- | Create an empty D3D11 offscreen target pool.
newD3dTargetPool :: IO D3dTargetPool
newD3dTargetPool = D3dTargetPool <$> newIORef IM.empty

-- | Destroy all pooled D3D11 offscreen textures.
destroyD3dTargetPool :: D3dTargetPool -> IO ()
destroyD3dTargetPool (D3dTargetPool ref) = do
  slots <- readIORef ref
  forM_ (IM.elems slots) $ \s ->
    when (dtsTex s /= nullPtr) (d3d11DestroyTexture (dtsTex s))
  writeIORef ref IM.empty

-- | Acquire a 64px-bucketed RGBA8 D3D11 offscreen render target, allocating a
-- new texture when no free slot fits within 2x of the needed size.
acquireD3dTarget :: Ptr () -> D3dTargetPool -> IO () -> Int -> Int -> IO (Int, Int, Int)
acquireD3dTarget d3d (D3dTargetPool ref) beforeAlloc minW minH
  | d3d == nullPtr = pure (-1, 0, 0)
  | otherwise = do
      let needW = if minW > 0 then (minW + 63) .&. complement 63 else 64
          needH = if minH > 0 then (minH + 63) .&. complement 63 else 64
          fits s =
            not (dtsInUse s)
              && dtsTex s /= nullPtr
              && dtsCapW s >= needW
              && dtsCapH s >= needH
              && dtsCapW s <= needW * 2
              && dtsCapH s <= needH * 2
      slots <- readIORef ref
      case [(k, s) | (k, s) <- IM.toAscList slots, fits s] of
        (slot, s) : _ -> do
          writeIORef ref (IM.insert slot s {dtsInUse = True} slots)
          pure (slot, dtsCapW s, dtsCapH s)
        [] -> do
          beforeAlloc
          tex <- d3d11CreateTexture d3d (fromIntegral needW) (fromIntegral needH) 1
          if tex == nullPtr
            then do
              hPutStrLn stderr "nano-ui-sdl: D3D11 offscreen target creation failed"
              pure (-1, 0, 0)
            else do
              let slot = IM.size slots
                  entry = D3dTargetSlot tex needW needH True
              writeIORef ref (IM.insert slot entry slots)
              pure (slot, needW, needH)

-- | Return a pooled D3D11 target slot for reuse.
releaseD3dTarget :: D3dTargetPool -> Int -> IO ()
releaseD3dTarget (D3dTargetPool ref) slot =
  modifyIORef' ref (IM.adjust (\s -> s {dtsInUse = False}) slot)

-- | Look up the @NanoUiD3D11Tex@ pointer of a pooled target slot.
lookupD3dTarget :: D3dTargetPool -> Int -> IO (Maybe (Ptr ()))
lookupD3dTarget (D3dTargetPool ref) slot = do
  m <- IM.lookup slot <$> readIORef ref
  pure $ case m of
    Just s | dtsTex s /= nullPtr -> Just (dtsTex s)
    _ -> Nothing

-- | Bind pooled D3D11 target @slot@ (>= 0) with standard premultiplied-alpha
-- accumulation ('d3dBlendAlpha'), or restore @rootTarget@ with @rootBlend@
-- when @slot < 0@, resetting clip and optionally clearing to transparent black.
bindD3dTarget ::
  Ptr () ->
  D3dTargetPool ->
  IO () ->
  IO () ->
  Int ->
  Ptr () ->
  CInt ->
  Bool ->
  IO Bool
bindD3dTarget d3d (D3dTargetPool ref) flush resetClip slot rootTarget rootBlend clearTransparent
  | d3d == nullPtr = pure False
  | otherwise = do
      flush
      slots <- readIORef ref
      let mSlot = IM.lookup slot slots
          (target, blend) = case mSlot of
            Just s -> (dtsTex s, d3dBlendAlpha)
            Nothing -> (rootTarget, rootBlend)
      ok <- (/= 0) <$> d3d11SetTarget d3d target blend
      if not ok
        then pure False
        else do
          resetClip
          when clearTransparent $ d3d11Clear d3d 0 0 0 0
          pure True

foreign import ccall safe "nano_ui_d3d11_create_window_and_renderer"
  c_d3d11CreateWindowAndRenderer ::
    CString -> CInt -> CInt -> Word64 -> CInt -> Ptr (Ptr SDL_Window) -> IO (Ptr ())

-- | Release the Direct3D 11 + DirectComposition renderer.
foreign import ccall safe "nano_ui_d3d11_destroy"
  d3d11Destroy :: Ptr () -> IO ()

-- | Destroy an @SDL_Window@ created by 'd3d11CreateWindowAndRenderer' together
-- with its owned Win32 @HWND@.
foreign import ccall safe "nano_ui_d3d11_destroy_window"
  d3d11DestroyWindow :: Ptr SDL_Window -> IO ()

-- | Whether HLSL fragment shader compilation via @d3dcompiler_47.dll@ is available.
foreign import ccall unsafe "nano_ui_d3d11_has_shaders"
  d3d11HasShaders :: Ptr () -> IO CInt

-- | Query the window's pixel dimensions (falling back to the swapchain size).
foreign import ccall unsafe "nano_ui_d3d11_output_size"
  d3d11OutputSize :: Ptr () -> Ptr CInt -> Ptr CInt -> IO ()

-- | Query the active D3D11 swapchain viewport dimensions in pixels.
foreign import ccall unsafe "nano_ui_d3d11_swapchain_size"
  d3d11SwapchainSize :: Ptr () -> Ptr CInt -> Ptr CInt -> IO ()

-- | Query the allocated D3D11 swapchain backbuffer capacity in pixels.
foreign import ccall unsafe "nano_ui_d3d11_swapchain_capacity"
  d3d11SwapchainCapacity :: Ptr () -> Ptr CInt -> Ptr CInt -> IO ()

-- | Whether the allocated swapchain capacity exceeds the active viewport size.
foreign import ccall unsafe "nano_ui_d3d11_is_oversized"
  d3d11IsOversized :: Ptr () -> IO CInt

-- | Resize the DirectComposition swapchain to exact @(w, h)@ pixels if changed.
foreign import ccall safe "nano_ui_d3d11_resize"
  d3d11Resize :: Ptr () -> CInt -> CInt -> IO CInt

-- | Resize the DirectComposition swapchain for @(w, h)@ pixels; when
-- @bucketed /= 0@ (during modal drags), grows capacity in coarse buckets so
-- consecutive resize steps skip @ResizeBuffers@.
foreign import ccall safe "nano_ui_d3d11_resize_live"
  d3d11ResizeLive :: Ptr () -> CInt -> CInt -> CInt -> IO CInt

-- | Create an RGBA8 D3D11 texture (render target when the last flag is non-zero).
foreign import ccall unsafe "nano_ui_d3d11_create_texture"
  d3d11CreateTexture :: Ptr () -> CInt -> CInt -> CInt -> IO (Ptr ())

-- | Destroy a @NanoUiD3D11Tex@.
foreign import ccall unsafe "nano_ui_d3d11_destroy_texture"
  d3d11DestroyTexture :: Ptr () -> IO ()

-- | Upload a sub-rectangle of tightly or strided RGBA8 pixels into a D3D11 texture.
foreign import ccall unsafe "nano_ui_d3d11_update_texture"
  d3d11UpdateTexture :: Ptr () -> Ptr () -> CInt -> CInt -> CInt -> CInt -> Ptr Word8 -> CInt -> IO CInt

-- | Bind a render target (@nullPtr@ selects the swapchain) and draw blend mode.
foreign import ccall unsafe "nano_ui_d3d11_set_target"
  d3d11SetTarget :: Ptr () -> Ptr () -> CInt -> IO CInt

-- | Return the currently bound @NanoUiD3D11Tex@ target, or @nullPtr@ for the swapchain.
foreign import ccall unsafe "nano_ui_d3d11_get_target"
  d3d11GetTarget :: Ptr () -> IO (Ptr ())

-- | Change the active draw blend mode without rebinding the render target.
foreign import ccall unsafe "nano_ui_d3d11_set_blend"
  d3d11SetBlend :: Ptr () -> CInt -> IO ()

-- | Return the active draw blend mode constant.
foreign import ccall unsafe "nano_ui_d3d11_get_blend"
  d3d11GetBlend :: Ptr () -> IO CInt

-- | Clear the currently bound render target to RGBA bytes.
foreign import ccall unsafe "nano_ui_d3d11_clear"
  d3d11Clear :: Ptr () -> Word8 -> Word8 -> Word8 -> Word8 -> IO ()

-- | Begin a D3D11 draw pass at the given pixel scale and total index count.
foreign import ccall unsafe "nano_ui_d3d11_begin_pass"
  d3d11BeginPass :: Ptr () -> CFloat -> CInt -> IO ()

-- | End a D3D11 draw pass, clearing scissor state and shader resource bindings.
foreign import ccall unsafe "nano_ui_d3d11_end_pass"
  d3d11EndPass :: Ptr () -> IO ()

-- | Set or clear the D3D11 scissor clip rectangle in device pixels.
foreign import ccall unsafe "nano_ui_d3d11_set_clip"
  d3d11SetClip :: Ptr () -> CInt -> CInt -> CInt -> CInt -> CInt -> IO ()

-- | Set the layout-unit origin offset for offscreen Tier 2 effect passes.
foreign import ccall unsafe "nano_ui_d3d11_set_origin"
  d3d11SetOrigin :: Ptr () -> CFloat -> CFloat -> IO ()

-- | Draw a coalesced plain range from the core's 32-byte vertex buffer.
foreign import ccall unsafe "nano_ui_d3d11_draw_plain"
  d3d11DrawPlain :: Ptr () -> Ptr Word8 -> CInt -> Ptr Word8 -> CInt -> CInt -> Ptr () -> IO ()

-- | Draw a Tier 1 custom HLSL shader range. Returns non-zero on success.
foreign import ccall unsafe "nano_ui_d3d11_draw_shader"
  d3d11DrawShader ::
    Ptr () -> Ptr Word8 -> CInt -> Ptr Word8 -> CInt -> CInt -> Ptr ()
    -> Word64 -> Ptr Word8 -> CInt -> Ptr Word8 -> CInt -> IO CInt

-- | Composite a Tier 2 offscreen target quad through a cached HLSL shader.
foreign import ccall unsafe "nano_ui_d3d11_composite_effect"
  d3d11CompositeEffect ::
    Ptr () -> Ptr ()
    -> CFloat -> CFloat -> CFloat -> CFloat
    -> CFloat -> CFloat -> CFloat -> CFloat
    -> Word64 -> Ptr Word8 -> CInt -> Ptr Word8 -> CInt -> IO CInt

-- | Unshaded premultiplied-alpha quad fallback for Tier 2 effects.
foreign import ccall unsafe "nano_ui_d3d11_blit_quad_premul"
  d3d11BlitQuadPremul ::
    Ptr () -> Ptr ()
    -> CFloat -> CFloat -> CFloat -> CFloat
    -> CFloat -> CFloat -> CFloat -> CFloat -> IO ()

-- | Copy the used top-left region of a retained D3D11 texture onto the
-- swapchain, optionally stretching, premultiplying alpha, or bucketing
-- swapchain capacity during live resize.
foreign import ccall safe "nano_ui_d3d11_copy_retain_to_swapchain"
  d3d11CopyRetainToSwapchain :: Ptr () -> Ptr () -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> CInt -> IO CInt

-- | Present the DirectComposition swapchain (@immediate /= 0@ presents with
-- @sync_interval = 0@ without waiting for vblank).
foreign import ccall safe "nano_ui_d3d11_present"
  d3d11Present :: Ptr () -> CInt -> CInt -> IO CInt

-- | Read back a rectangle of RGBA32 pixels from a D3D11 texture or the
-- swapchain (when the texture pointer is @nullPtr@).
foreign import ccall unsafe "nano_ui_d3d11_read_pixels"
  d3d11ReadPixels :: Ptr () -> Ptr () -> CInt -> CInt -> CInt -> CInt -> Ptr Word8 -> IO CInt

-- | Control the runtime vsync override on the D3D11 renderer.
foreign import ccall unsafe "nano_ui_d3d11_set_vsync"
  d3d11SetVsync :: Ptr () -> CInt -> IO ()

-- | Query the runtime vsync override on the D3D11 renderer.
foreign import ccall unsafe "nano_ui_d3d11_get_vsync"
  d3d11GetVsync :: Ptr () -> IO CInt
