{-# OPTIONS_HADDOCK not-home #-}

-- | SDL 3.4 GPU renderer creation, shader/render-state caching, and live-resize
-- 1:1 swapchain presentation. All SDL 3.4 calls are guarded by the runtime SDL
-- version so SDL 3.2 sessions never pollute @SDL_GetError@.
module NanoUI.Sdl.Internal.Gpu
  ( GpuState
  , newGpuState
  , destroyGpuState
  , gpuHasDevice
  , gpuEnsureWhiteTex
  , gpuBindShader
  , presentGpuRetainImpl
  , createWindowAndGpuRenderer
  , rendererHasGpu
  , rendererHasShaders
  ) where

import Control.Monad (forM_, void, when)
import Data.Bits ((.&.), (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe qualified as BSU
import Data.Int (Int32)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as TE
import Data.Word (Word32, Word64, Word8)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import NanoUI (Color, colorA, colorB, colorG, colorR)
import NanoUI.Backend (ShaderProgram (..))
import NanoUI.Sdl.Internal.Display (outPair)
import NanoUI.Sdl.Internal.Error (withSdlError)
import SDL3.Sys.Bindgen.Gpu
  ( SDL_GPUBlitInfo (..)
  , SDL_GPUBlitRegion (..)
  , SDL_GPUDevice
  , SDL_GPUShader
  , SDL_GPUShaderCreateInfo (..)
  )
import SDL3.Sys.Bindgen.Gpu qualified as GpuBind
import SDL3.Sys.Bindgen.Pixels (SDL_FColor (..))
import SDL3.Sys.Bindgen.Pixels qualified as Pixels
import SDL3.Sys.Bindgen.Properties (SDL_PropertiesID (..))
import SDL3.Sys.Bindgen.Rect (SDL_Rect (..))
import SDL3.Sys.Bindgen.Render
  ( SDL_GPURenderState
  , SDL_GPURenderStateCreateInfo (..)
  , SDL_Renderer
  , SDL_Texture
  , sDL_PROP_RENDERER_CREATE_GPU_SHADERS_MSL_BOOLEAN
  , sDL_PROP_RENDERER_CREATE_GPU_SHADERS_SPIRV_BOOLEAN
  , sDL_PROP_RENDERER_CREATE_NAME_STRING
  , sDL_PROP_RENDERER_CREATE_WINDOW_POINTER
  , sDL_PROP_TEXTURE_GPU_TEXTURE_POINTER
  )
import SDL3.Sys.Bindgen.Render qualified as RenderBind
import SDL3.Sys.Bindgen.Runtime.PtrConst qualified as PtrConst
import SDL3.Sys.Bindgen.Surface qualified as SurfaceBind
import SDL3.Sys.Bindgen.Video (SDL_Window, SDL_WindowFlags)
import SDL3.Sys.Blendmode qualified as Blend
import SDL3.Sys.Gpu
  ( acquireGPUCommandBufferSafe
  , blitGPUTexture
  , cancelGPUCommandBuffer
  , createGPUShader
  , getGPUShaderFormats
  , releaseGPUShader
  , setGPUAllowedFramesInFlight
  , submitGPUCommandBufferSafe
  , waitAndAcquireGPUSwapchainTextureSafe
  )
import SDL3.Sys.Gpu qualified as Gpu
import SDL3.Sys.Properties
  ( createProperties
  , destroyProperties
  , getNumberProperty
  , getPointerProperty
  , setBooleanProperty
  , setNumberProperty
  , setPointerProperty
  , setStringProperty
  )
import SDL3.Sys.Render
  ( createGPURenderState
  , createRendererWithPropertiesSafe
  , createTexture
  , destroyGPURenderState
  , destroyTexture
  , getGPURendererDevice
  , getRenderOutputSize
  , getRendererProperties
  , getTextureProperties
  , renderReadPixelsSafe
  , setGPURenderState
  , setGPURenderStateFragmentUniforms
  , setRenderScale
  , setRenderTarget
  , setTextureBlendMode
  , updateTexture
  )
import SDL3.Sys.Surface (destroySurface)
import SDL3.Sys.Version (getVersion)
import SDL3.Sys.Video (createWindowSafe, destroyWindowSafe)
import System.IO (hPutStrLn, stderr)

sdlVersion34, sdlVersion35 :: Int32
sdlVersion34 = 3004000
sdlVersion35 = 3005000

propGpuBbW, propGpuBbH :: BS.ByteString
propGpuBbW = "nano_ui.gpu_bb_w"
propGpuBbH = "nano_ui.gpu_bb_h"

withPropName :: BS.ByteString -> (PtrConst.PtrConst a -> IO b) -> IO b
withPropName bs k = BS.useAsCString bs (k . PtrConst.unsafeFromPtr . castPtr)

logSdlError :: String -> IO ()
logSdlError what = withSdlError ("nano-ui-sdl: " ++ what) >>= hPutStrLn stderr

-- | Cached SDL 3.4 GPU device state, compiled fragment shaders, white fallback
-- texture, and SDL 3.4 backbuffer dimensions.
data GpuState = GpuState
  { gsDevice :: !(Ptr SDL_GPUDevice)
  , gsBbSize :: !(IORef (Int, Int))
  , gsWhiteTex :: !(IORef (Ptr SDL_Texture))
  , gsShaders :: !(IORef (Map.Map Word64 (Maybe (Ptr SDL_GPUShader, Ptr SDL_GPURenderState))))
  }

-- | Create GPU shader cache state for a renderer, recording SDL 3.4's initial
-- GPU backbuffer size when backed by an SDL 3.4 GPU device.
newGpuState :: Ptr SDL_Renderer -> IO GpuState
newGpuState ren
  | ren == nullPtr = GpuState nullPtr <$> newIORef (0, 0) <*> newIORef nullPtr <*> newIORef Map.empty
  | otherwise = do
      ver <- getVersion
      dev <- if ver >= sdlVersion34 then getGPURendererDevice ren else pure nullPtr
      bb <-
        if dev /= nullPtr
          then do
            rprops <- getRendererProperties ren
            bw <- if rprops /= 0 then fromIntegral <$> withPropName propGpuBbW (\p -> getNumberProperty rprops p 0) else pure 0
            bh <- if rprops /= 0 then fromIntegral <$> withPropName propGpuBbH (\p -> getNumberProperty rprops p 0) else pure 0
            if bw > 0 && bh > 0
              then pure (bw, bh)
              else do
                (ok, ow, oh) <- outPair (getRenderOutputSize ren)
                pure (if ok then (fromIntegral ow, fromIntegral oh) else (0, 0))
          else pure (0, 0)
      GpuState dev <$> newIORef bb <*> newIORef nullPtr <*> newIORef Map.empty

-- | Release all cached GPU render states, GPU shaders, and the white texture.
destroyGpuState :: GpuState -> IO ()
destroyGpuState gs = do
  shaders <- readIORef (gsShaders gs)
  forM_ (Map.elems shaders) $ \case
    Nothing -> pure ()
    Just (sh, st) -> do
      when (st /= nullPtr) (destroyGPURenderState st)
      when (sh /= nullPtr && gsDevice gs /= nullPtr) (releaseGPUShader (gsDevice gs) sh)
  writeIORef (gsShaders gs) Map.empty
  wt <- readIORef (gsWhiteTex gs)
  when (wt /= nullPtr) $ do
    destroyTexture wt
    writeIORef (gsWhiteTex gs) nullPtr

-- | Whether the renderer is backed by an SDL 3.4 GPU device.
{-# INLINE gpuHasDevice #-}
gpuHasDevice :: GpuState -> Bool
gpuHasDevice gs = gsDevice gs /= nullPtr

-- | Return (creating on first use) a 1x1 opaque white texture so SDL's GPU
-- renderer selects its textured vertex pipeline (supplying v_color and v_uv).
gpuEnsureWhiteTex :: Ptr SDL_Renderer -> GpuState -> IO (Ptr SDL_Texture)
gpuEnsureWhiteTex ren gs = do
  cached <- readIORef (gsWhiteTex gs)
  if cached /= nullPtr
    then pure cached
    else do
      tex <- createTexture ren Pixels.SDL_PIXELFORMAT_RGBA32 RenderBind.SDL_TEXTUREACCESS_STATIC 1 1
      if tex == nullPtr
        then pure nullPtr
        else do
          with (0xFFFFFFFF :: Word32) $ \wp ->
            void $ updateTexture tex (PtrConst.unsafeFromPtr nullPtr) (PtrConst.unsafeFromPtr (castPtr wp)) 4
          void $ setTextureBlendMode tex Blend.SDL_BLENDMODE_BLEND
          writeIORef (gsWhiteTex gs) tex
          pure tex

-- | Look up or compile a cached GPU fragment shader, upload its fragment
-- uniform block (if non-empty), and activate its 'SDL_GPURenderState'.
gpuBindShader ::
  Ptr SDL_Renderer ->
  GpuState ->
  ShaderProgram ->
  Word64 ->
  Bool ->
  Ptr Word8 ->
  Int ->
  IO Bool
gpuBindShader ren gs prog hash needsTex uPtr uLen
  | gsDevice gs == nullPtr = pure False
  | otherwise = do
      mEntry <- Map.lookup hash <$> readIORef (gsShaders gs)
      mState <- case mEntry of
        Just res -> pure (snd <$> res)
        Nothing -> do
          created <- compileGpuShader ren (gsDevice gs) prog needsTex
          modifyIORef' (gsShaders gs) (Map.insert hash created)
          pure (snd <$> created)
      case mState of
        Nothing -> pure False
        Just st -> do
          uOk <-
            if uLen > 0 && uPtr /= nullPtr
              then do
                ok <- setGPURenderStateFragmentUniforms st 0 (PtrConst.unsafeFromPtr (castPtr uPtr)) (fromIntegral uLen)
                if ok then pure True else logSdlError "SDL_SetGPURenderStateFragmentUniforms failed" >> pure False
              else pure True
          if not uOk
            then pure False
            else do
              ok <- setGPURenderState ren st
              if ok then pure True else logSdlError "SDL_SetGPURenderState failed" >> pure False

compileGpuShader ::
  Ptr SDL_Renderer ->
  Ptr SDL_GPUDevice ->
  ShaderProgram ->
  Bool ->
  IO (Maybe (Ptr SDL_GPUShader, Ptr SDL_GPURenderState))
compileGpuShader ren dev prog needsTex = do
  fmts <- getGPUShaderFormats dev
  let pick
        | (fmts .&. Gpu.SDL_GPU_SHADERFORMAT_SPIRV) /= 0
        , Just spv <- spSpirv prog
        , not (BS.null spv) =
            Just (Gpu.SDL_GPU_SHADERFORMAT_SPIRV, spv, "main" :: BS.ByteString)
        | (fmts .&. Gpu.SDL_GPU_SHADERFORMAT_MSL) /= 0
        , Just mslText <- spMsl prog
        , let msl = TE.encodeUtf8 mslText
        , not (BS.null msl) =
            Just (Gpu.SDL_GPU_SHADERFORMAT_MSL, msl, "main0" :: BS.ByteString)
        | otherwise = Nothing
  case pick of
    Nothing -> pure Nothing
    Just (fmt, codeBs, entryName) ->
      BSU.unsafeUseAsCStringLen codeBs $ \(codePtr, codeLen) ->
        BS.useAsCString entryName $ \entryPtr -> do
          let sci =
                SDL_GPUShaderCreateInfo
                  (fromIntegral codeLen)
                  (PtrConst.unsafeFromPtr (castPtr codePtr))
                  (PtrConst.unsafeFromPtr entryPtr)
                  fmt
                  GpuBind.SDL_GPU_SHADERSTAGE_FRAGMENT
                  (if needsTex then 1 else 0)
                  0
                  0
                  1
                  (SDL_PropertiesID 0)
          shader <- with sci (createGPUShader dev . PtrConst.unsafeFromPtr)
          if shader == nullPtr
            then logSdlError "SDL_CreateGPUShader failed" >> pure Nothing
            else do
              let rsci =
                    SDL_GPURenderStateCreateInfo
                      shader
                      0
                      (PtrConst.unsafeFromPtr nullPtr)
                      0
                      (PtrConst.unsafeFromPtr nullPtr)
                      0
                      (PtrConst.unsafeFromPtr nullPtr)
                      (SDL_PropertiesID 0)
              state <- with rsci (createGPURenderState ren . PtrConst.unsafeFromPtr)
              if state == nullPtr
                then do
                  logSdlError "SDL_CreateGPURenderState failed"
                  releaseGPUShader dev shader
                  pure Nothing
                else pure (Just (shader, state))

-- | On SDL 3.4.x's @"gpu"@ renderer, @GPU_RenderPresent@ blits its internal
-- backbuffer (still at the pre-resize size) linearly stretched onto the new
-- swapchain before recreating the backbuffer. While a live resize is active
-- and the frame size differs from that backbuffer, submit the retained-target
-- draws and blit 1:1 to the swapchain. Once live resize ends, record the new
-- size and return 'False' so one standard present recreates the backbuffer.
presentGpuRetainImpl ::
  Ptr SDL_Renderer ->
  GpuState ->
  IO () ->
  IO () ->
  Ptr SDL_Window ->
  Ptr SDL_Texture ->
  Int ->
  Int ->
  Bool ->
  Color ->
  IO Bool
presentGpuRetainImpl ren gs flushAndLeave resetClip win retain rw rh inResize clear
  | ren == nullPtr || win == nullPtr || retain == nullPtr || rw <= 0 || rh <= 0 || gsDevice gs == nullPtr =
      pure False
  | otherwise = do
      ver <- getVersion
      if ver >= sdlVersion35
        then pure False
        else do
          (bbW, bbH) <- readIORef (gsBbSize gs)
          if rw == bbW && rh == bbH
            then pure False
            else
              if not inResize
                then writeIORef (gsBbSize gs) (rw, rh) >> pure False
                else do
                  tprops <- getTextureProperties retain
                  srcTex <-
                    if tprops /= 0
                      then castPtr <$> withPropName sDL_PROP_TEXTURE_GPU_TEXTURE_POINTER (\p -> getPointerProperty tprops p nullPtr)
                      else pure nullPtr
                  if srcTex == nullPtr
                    then pure False
                    else do
                      let dev = gsDevice gs
                      flushAndLeave
                      -- Submit SDL_render_gpu's internal command buffer for retain
                      -- without touching the window swapchain.
                      void $ setRenderTarget ren retain
                      syncSurf <- with (SDL_Rect 0 0 1 1) (renderReadPixelsSafe ren . PtrConst.unsafeFromPtr)
                      when (syncSurf /= nullPtr) (destroySurface syncSurf)
                      cmd <- acquireGPUCommandBufferSafe dev
                      if cmd == nullPtr
                        then void (setRenderTarget ren nullPtr) >> pure False
                        else alloca $ \swapPtr -> alloca $ \swPtr -> alloca $ \shPtr -> do
                          ok <- waitAndAcquireGPUSwapchainTextureSafe cmd win swapPtr swPtr shPtr
                          if not ok
                            then do
                              void $ cancelGPUCommandBuffer cmd
                              void $ setRenderTarget ren nullPtr
                              pure False
                            else do
                              swapchain <- peek swapPtr
                              sw <- peek swPtr
                              sh <- peek shPtr
                              when (swapchain /= nullPtr && sw > 0 && sh > 0) $ do
                                let cw = min (fromIntegral rw) sw
                                    ch = min (fromIntegral rh) sh
                                    loadOp = if cw < sw || ch < sh then GpuBind.SDL_GPU_LOADOP_CLEAR else GpuBind.SDL_GPU_LOADOP_DONT_CARE
                                    clearCol =
                                      SDL_FColor
                                        (realToFrac (colorR clear) / 255)
                                        (realToFrac (colorG clear) / 255)
                                        (realToFrac (colorB clear) / 255)
                                        (realToFrac (colorA clear) / 255)
                                    blit =
                                      SDL_GPUBlitInfo
                                        (SDL_GPUBlitRegion srcTex 0 0 0 0 cw ch)
                                        (SDL_GPUBlitRegion swapchain 0 0 0 0 cw ch)
                                        loadOp
                                        clearCol
                                        SurfaceBind.SDL_FLIP_NONE
                                        GpuBind.SDL_GPU_FILTER_NEAREST
                                        0
                                        0
                                        0
                                        0
                                with blit (blitGPUTexture cmd . PtrConst.unsafeFromPtr)
                              void $ submitGPUCommandBufferSafe cmd
                              void $ setRenderTarget ren nullPtr
                              void $ setRenderScale ren 1 1
                              resetClip
                              pure True

-- | Create a window paired with SDL 3.4's @"gpu"@ renderer supporting SPIR-V
-- and MSL fragment shaders. Returns 'Nothing' on failure or SDL < 3.4 so
-- 'NanoUI.Backend.Sdl.RenderDriverAuto' can fall back cleanly.
createWindowAndGpuRenderer ::
  CString -> Int32 -> Int32 -> SDL_WindowFlags -> IO (Maybe (Ptr SDL_Window, Ptr SDL_Renderer))
createWindowAndGpuRenderer title w h flags = do
  ver <- getVersion
  if ver < sdlVersion34
    then pure Nothing
    else do
      win <- createWindowSafe (PtrConst.unsafeFromPtr title) w h flags
      if win == nullPtr
        then pure Nothing
        else do
          props <- createProperties
          ren <-
            if props == 0
              then pure nullPtr
              else do
                void $ withPropName sDL_PROP_RENDERER_CREATE_WINDOW_POINTER (\p -> setPointerProperty props p (castPtr win))
                void $ BS.useAsCString "gpu" $ \gpuName ->
                  withPropName sDL_PROP_RENDERER_CREATE_NAME_STRING (\p -> setStringProperty props p (PtrConst.unsafeFromPtr gpuName))
                void $ withPropName sDL_PROP_RENDERER_CREATE_GPU_SHADERS_SPIRV_BOOLEAN (\p -> setBooleanProperty props p True)
                void $ withPropName sDL_PROP_RENDERER_CREATE_GPU_SHADERS_MSL_BOOLEAN (\p -> setBooleanProperty props p True)
                r <- createRendererWithPropertiesSafe props
                destroyProperties props
                pure r
          if ren == nullPtr
            then destroyWindowSafe win >> pure Nothing
            else do
              -- Limit frames in flight to 1 so live resize drags never queue
              -- stale-size frames behind the current border step.
              dev <- getGPURendererDevice ren
              when (dev /= nullPtr) $ void (setGPUAllowedFramesInFlight dev 1)
              -- Record the initial GPU backbuffer size before zoom/frame refits.
              (ok, bbW, bbH) <- outPair (getRenderOutputSize ren)
              when ok $ do
                rprops <- getRendererProperties ren
                when (rprops /= 0) $ do
                  void $ withPropName propGpuBbW (\p -> setNumberProperty rprops p (fromIntegral bbW))
                  void $ withPropName propGpuBbH (\p -> setNumberProperty rprops p (fromIntegral bbH))
              pure (Just (win, ren))

-- | Report whether @renderer@ is backed by an SDL 3.4 GPU device.
rendererHasGpu :: Ptr SDL_Renderer -> IO Bool
rendererHasGpu ren
  | ren == nullPtr = pure False
  | otherwise = do
      ver <- getVersion
      if ver < sdlVersion34 then pure False else (/= nullPtr) <$> getGPURendererDevice ren

-- | Report whether @renderer@ can execute @nano-ui-shader@ programs via either
-- SDL 3.4's @"gpu"@ driver (SPIR-V/MSL) or OpenGL 3.2+ (GLSL 150).
rendererHasShaders :: Ptr SDL_Renderer -> IO Bool
rendererHasShaders ren
  | ren == nullPtr = pure False
  | otherwise = do
      ver <- getVersion
      dev <- if ver >= sdlVersion34 then getGPURendererDevice ren else pure nullPtr
      if dev /= nullPtr
        then do
          fmts <- getGPUShaderFormats dev
          pure ((fmts .&. (Gpu.SDL_GPU_SHADERFORMAT_SPIRV .|. Gpu.SDL_GPU_SHADERFORMAT_MSL)) /= 0)
        else (/= 0) <$> c_glProbe ren

foreign import ccall unsafe "nano_ui_gl_probe"
  c_glProbe :: Ptr SDL_Renderer -> IO CInt
