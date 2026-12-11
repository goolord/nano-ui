{-# OPTIONS_HADDOCK not-home #-}

-- | Pooled 64px-bucketed RGBA32 offscreen render target textures for Tier 2
-- subtree shader effects, shared by the SDL GPU, OpenGL, and Direct3D 11
-- backends.
module NanoUI.Sdl.Internal.TargetPool
  ( TargetPool
  , newTargetPool
  , destroyTargetPool
  , acquireTarget
  , acquireD3dTarget
  , releaseTarget
  , lookupTarget
  , bindTarget
  , bindD3dTarget
  ) where

import Control.Monad (forM_, void, when)
import Data.Bits (complement, (.&.))
import Data.IntMap.Strict qualified as IM
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Foreign.C.Types (CInt)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import NanoUI.Sdl.Internal.D3D11 (d3d11Clear, d3d11CreateTexture, d3d11SetTarget, d3dBlendAlpha)
import NanoUI.Sdl.Internal.Error (withSdlError)
import SDL3.Sys.Bindgen.Blendmode (SDL_BlendMode)
import SDL3.Sys.Bindgen.Pixels qualified as Pixels
import SDL3.Sys.Bindgen.Render (SDL_Renderer, SDL_Texture)
import SDL3.Sys.Bindgen.Render qualified as RenderBind
import SDL3.Sys.Bindgen.Surface qualified as SurfaceBind
import SDL3.Sys.Blendmode qualified as Blend
import SDL3.Sys.Render
  ( createTexture
  , getRenderDrawBlendMode
  , renderClear
  , setRenderDrawBlendMode
  , setRenderDrawColor
  , setRenderTarget
  , setTextureBlendMode
  , setTextureScaleMode
  )
import System.IO (hPutStrLn, stderr)

data TargetSlot = TargetSlot
  { tsTex :: !(Ptr ())
  , tsCapW :: !Int
  , tsCapH :: !Int
  , tsInUse :: !Bool
  }

-- | Pool of offscreen render targets shared by GPU, OpenGL, and D3D11 Tier 2 effects.
data TargetPool = TargetPool
  { tpSlots :: !(IORef (IM.IntMap TargetSlot))
  , tpSavedBlend :: !(IORef (Maybe SDL_BlendMode))
  }

-- | Create an empty offscreen target pool.
newTargetPool :: IO TargetPool
newTargetPool = TargetPool <$> newIORef IM.empty <*> newIORef Nothing

-- | Destroy all pooled offscreen textures using the backend's destructor.
destroyTargetPool :: (Ptr () -> IO ()) -> TargetPool -> IO ()
destroyTargetPool freeTex tp = do
  slots <- readIORef (tpSlots tp)
  forM_ (IM.elems slots) $ \s ->
    when (tsTex s /= nullPtr) (freeTex (tsTex s))
  writeIORef (tpSlots tp) IM.empty
  writeIORef (tpSavedBlend tp) Nothing

acquireTargetWith :: TargetPool -> IO () -> (Int -> Int -> IO (Ptr ())) -> Int -> Int -> IO (Int, Int, Int)
acquireTargetWith tp beforeAlloc allocTex minW minH = do
  let needW = if minW > 0 then (minW + 63) .&. complement 63 else 64
      needH = if minH > 0 then (minH + 63) .&. complement 63 else 64
      fits s =
        not (tsInUse s)
          && tsTex s /= nullPtr
          && tsCapW s >= needW
          && tsCapH s >= needH
          && tsCapW s <= needW * 2
          && tsCapH s <= needH * 2
  slots <- readIORef (tpSlots tp)
  case [(k, s) | (k, s) <- IM.toAscList slots, fits s] of
    (slot, s) : _ -> do
      writeIORef (tpSlots tp) (IM.insert slot s {tsInUse = True} slots)
      pure (slot, tsCapW s, tsCapH s)
    [] -> do
      beforeAlloc
      tex <- allocTex needW needH
      if tex == nullPtr
        then pure (-1, 0, 0)
        else do
          let slot = IM.size slots
              entry = TargetSlot tex needW needH True
          writeIORef (tpSlots tp) (IM.insert slot entry slots)
          pure (slot, needW, needH)

-- | Acquire a 64px-bucketed RGBA32 SDL offscreen render target, allocating a
-- new texture (after invoking @beforeAlloc@ to leave any active GL pass) when
-- no pooled slot fits within 2x of the needed size.
acquireTarget :: Ptr SDL_Renderer -> TargetPool -> IO () -> Int -> Int -> IO (Int, Int, Int)
acquireTarget ren tp beforeAlloc minW minH
  | ren == nullPtr = pure (-1, 0, 0)
  | otherwise =
      acquireTargetWith tp beforeAlloc alloc minW minH
  where
    alloc needW needH = do
      tex <- createTexture ren Pixels.SDL_PIXELFORMAT_RGBA32 RenderBind.SDL_TEXTUREACCESS_TARGET (fromIntegral needW) (fromIntegral needH)
      if tex == nullPtr
        then do
          withSdlError "nano-ui-sdl: offscreen target creation failed" >>= hPutStrLn stderr
          pure nullPtr
        else do
          void $ setTextureBlendMode tex Blend.SDL_BLENDMODE_BLEND
          void $ setTextureScaleMode tex SurfaceBind.SDL_SCALEMODE_LINEAR
          pure (castPtr tex)

-- | Acquire a 64px-bucketed RGBA8 Direct3D 11 offscreen render target.
acquireD3dTarget :: Ptr () -> TargetPool -> IO () -> Int -> Int -> IO (Int, Int, Int)
acquireD3dTarget d3d tp beforeAlloc minW minH
  | d3d == nullPtr = pure (-1, 0, 0)
  | otherwise =
      acquireTargetWith tp beforeAlloc alloc minW minH
  where
    alloc needW needH = do
      tex <- d3d11CreateTexture d3d (fromIntegral needW) (fromIntegral needH) 1
      when (tex == nullPtr) $
        hPutStrLn stderr "nano-ui-sdl: D3D11 offscreen target creation failed"
      pure tex

-- | Return a pooled target slot for reuse.
releaseTarget :: TargetPool -> Int -> IO ()
releaseTarget tp slot =
  modifyIORef' (tpSlots tp) (IM.adjust (\s -> s {tsInUse = False}) slot)

-- | Look up the native texture pointer of a pooled target slot.
lookupTarget :: TargetPool -> Int -> IO (Maybe (Ptr ()))
lookupTarget tp slot = do
  m <- IM.lookup slot <$> readIORef (tpSlots tp)
  pure $ case m of
    Just s | tsTex s /= nullPtr -> Just (tsTex s)
    _ -> Nothing

-- | Bind pooled SDL target @slot@ (>= 0) or @fallbackTarget@ when @slot < 0@,
-- saving and restoring the root target's draw blend mode around offscreen
-- effect spans and clearing to transparent black when requested.
bindTarget ::
  Ptr SDL_Renderer ->
  TargetPool ->
  IO () ->
  IO () ->
  Int ->
  Ptr SDL_Texture ->
  Bool ->
  IO Bool
bindTarget ren tp flushAndLeave resetClip slot fallbackTarget clearTransparent
  | ren == nullPtr = pure False
  | otherwise = do
      flushAndLeave
      slots <- readIORef (tpSlots tp)
      let mSlot = IM.lookup slot slots
          target = maybe fallbackTarget (castPtr . tsTex) mSlot
      ok <- setRenderTarget ren target
      if not ok
        then pure False
        else do
          -- Offscreen Tier 2 effect targets accumulate premultiplied alpha over
          -- transparent black via SDL_BLENDMODE_BLEND regardless of the root
          -- target's draw blend mode (e.g. transparent windows).
          case mSlot of
            Just _ -> do
              saved <- readIORef (tpSavedBlend tp)
              case saved of
                Nothing -> alloca $ \bmPtr -> do
                  got <- getRenderDrawBlendMode ren bmPtr
                  when got $ peek bmPtr >>= writeIORef (tpSavedBlend tp) . Just
                Just _ -> pure ()
              void $ setRenderDrawBlendMode ren Blend.SDL_BLENDMODE_BLEND
            Nothing -> do
              saved <- readIORef (tpSavedBlend tp)
              case saved of
                Just bm -> do
                  void $ setRenderDrawBlendMode ren bm
                  writeIORef (tpSavedBlend tp) Nothing
                Nothing -> pure ()
          resetClip
          when clearTransparent $ do
            void $ setRenderDrawColor ren 0 0 0 0
            void $ renderClear ren
          pure True

-- | Bind pooled Direct3D 11 target @slot@ (>= 0) with premultiplied-alpha
-- accumulation ('d3dBlendAlpha'), or restore @rootTarget@ with @rootBlend@
-- when @slot < 0@, resetting clip and optionally clearing to transparent black.
bindD3dTarget ::
  Ptr () ->
  TargetPool ->
  IO () ->
  IO () ->
  Int ->
  Ptr () ->
  CInt ->
  Bool ->
  IO Bool
bindD3dTarget d3d tp flush resetClip slot rootTarget rootBlend clearTransparent
  | d3d == nullPtr = pure False
  | otherwise = do
      flush
      slots <- readIORef (tpSlots tp)
      let (target, blend) = case IM.lookup slot slots of
            Just s -> (tsTex s, d3dBlendAlpha)
            Nothing -> (rootTarget, rootBlend)
      ok <- (/= 0) <$> d3d11SetTarget d3d target blend
      if not ok
        then pure False
        else do
          resetClip
          when clearTransparent $ d3d11Clear d3d 0 0 0 0
          pure True
