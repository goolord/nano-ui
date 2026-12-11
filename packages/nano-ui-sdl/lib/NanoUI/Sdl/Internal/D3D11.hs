{-# OPTIONS_HADDOCK not-home #-}

-- | Haskell FFI bindings for the native Windows Direct3D 11 +
-- DirectComposition backend (@cbits\/nano_ui_d3d11.c@). On non-Windows
-- platforms the C functions are no-op stubs returning null or zero.
module NanoUI.Sdl.Internal.D3D11
  ( d3dBlendAlpha
  , d3dBlendTransparentDraw
  , d3d11CreateWindowAndRenderer
  , d3d11Destroy
  , d3d11DestroyWindow
  , d3d11HasShaders
  , d3d11OutputSize
  , d3d11SwapchainSize
  , d3d11IsOversized
  , d3d11Resize
  , d3d11CreateTexture
  , d3d11DestroyTexture
  , d3d11UpdateTexture
  , d3d11SetTarget
  , d3d11GetTarget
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
  ) where

import Data.Word (Word64, Word8)
import Foreign.C.String (CString)
import Foreign.C.Types (CFloat (..), CInt (..))
import Foreign.Ptr (Ptr)
import SDL3.Sys.Bindgen.Stdinc (Uint64 (..))
import SDL3.Sys.Bindgen.Video (SDL_Window, SDL_WindowFlags (..))

-- | Blend mode constants matching @NANO_D3D11_BLEND_*@ in @nano_ui_d3d11.h@.
d3dBlendAlpha, d3dBlendTransparentDraw :: CInt
d3dBlendAlpha = 1
d3dBlendTransparentDraw = 3

-- | Create a Win32 @WS_EX_NOREDIRECTIONBITMAP@ window wrapped as an
-- @SDL_Window@ and attach a triple-buffered Direct3D 11 + DirectComposition
-- renderer to it. Returns @nullPtr@ when unavailable (non-Windows, dummy video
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

-- | Whether the allocated swapchain capacity exceeds the active viewport size.
foreign import ccall unsafe "nano_ui_d3d11_is_oversized"
  d3d11IsOversized :: Ptr () -> IO CInt

-- | Resize the DirectComposition swapchain for @(w, h)@ pixels; when
-- @bucketed /= 0@ (during modal drags), grows capacity in coarse buckets so
-- consecutive resize steps skip @ResizeBuffers@.
foreign import ccall safe "nano_ui_d3d11_resize"
  d3d11Resize :: Ptr () -> CInt -> CInt -> CInt -> IO CInt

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

-- | Present the DirectComposition swapchain with @sync_interval@ (0 or 1).
foreign import ccall safe "nano_ui_d3d11_present"
  d3d11Present :: Ptr () -> CInt -> IO CInt

-- | Read back a rectangle of RGBA32 pixels from a D3D11 texture or the
-- swapchain (when the texture pointer is @nullPtr@).
foreign import ccall unsafe "nano_ui_d3d11_read_pixels"
  d3d11ReadPixels :: Ptr () -> Ptr () -> CInt -> CInt -> CInt -> CInt -> Ptr Word8 -> IO CInt

-- | Control the runtime vsync override on the D3D11 renderer.
foreign import ccall unsafe "nano_ui_d3d11_set_vsync"
  d3d11SetVsync :: Ptr () -> CInt -> IO ()
