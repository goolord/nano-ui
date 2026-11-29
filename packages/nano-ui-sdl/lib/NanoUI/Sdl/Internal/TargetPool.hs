{-# OPTIONS_HADDOCK not-home #-}

-- | Pooled 64px-bucketed RGBA32 offscreen render target textures for Tier 2
-- subtree shader effects, with root draw blend-mode save/restore around
-- offscreen spans.
module NanoUI.Sdl.Internal.TargetPool
  ( TargetPool
  , newTargetPool
  , destroyTargetPool
  , acquireTarget
  , releaseTarget
  , lookupTarget
  , bindTarget
  ) where

import Control.Monad (forM_, void, when)
import Data.Bits (complement, (.&.))
import Data.IntMap.Strict qualified as IM
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, nullPtr)
import Foreign.Storable (peek)
import NanoUI.Sdl.Internal.Error (withSdlError)
import SDL3.Sys.Bindgen.Blendmode (SDL_BlendMode)
import SDL3.Sys.Bindgen.Pixels qualified as Pixels
import SDL3.Sys.Bindgen.Render (SDL_Renderer, SDL_Texture)
import SDL3.Sys.Bindgen.Render qualified as RenderBind
import SDL3.Sys.Bindgen.Surface qualified as SurfaceBind
import SDL3.Sys.Blendmode qualified as Blend
import SDL3.Sys.Render
  ( createTexture
  , destroyTexture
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
  { tsTex :: !(Ptr SDL_Texture)
  , tsCapW :: !Int
  , tsCapH :: !Int
  , tsInUse :: !Bool
  }

-- | Pool of offscreen render targets shared by GPU and OpenGL Tier 2 effects.
data TargetPool = TargetPool
  { tpSlots :: !(IORef (IM.IntMap TargetSlot))
  , tpSavedBlend :: !(IORef (Maybe SDL_BlendMode))
  }

-- | Create an empty offscreen target pool.
newTargetPool :: IO TargetPool
newTargetPool = TargetPool <$> newIORef IM.empty <*> newIORef Nothing

-- | Destroy all pooled offscreen textures.
destroyTargetPool :: TargetPool -> IO ()
destroyTargetPool tp = do
  slots <- readIORef (tpSlots tp)
  forM_ (IM.elems slots) $ \s ->
    when (tsTex s /= nullPtr) (destroyTexture (tsTex s))
  writeIORef (tpSlots tp) IM.empty
  writeIORef (tpSavedBlend tp) Nothing

-- | Acquire a 64px-bucketed RGBA32 offscreen render target, allocating a new
-- texture (after invoking @beforeAlloc@ to leave any active GL pass) when no
-- pooled slot fits within 2x of the needed size.
acquireTarget :: Ptr SDL_Renderer -> TargetPool -> IO () -> Int -> Int -> IO (Int, Int, Int)
acquireTarget ren tp beforeAlloc minW minH
  | ren == nullPtr = pure (-1, 0, 0)
  | otherwise = do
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
          -- SDL_CreateTexture mutates OpenGL texture/FBO state on the "opengl"
          -- renderer; flush any queued geometry and leave the active GL pass first.
          beforeAlloc
          tex <- createTexture ren Pixels.SDL_PIXELFORMAT_RGBA32 RenderBind.SDL_TEXTUREACCESS_TARGET (fromIntegral needW) (fromIntegral needH)
          if tex == nullPtr
            then do
              withSdlError "nano-ui-sdl: offscreen target creation failed" >>= hPutStrLn stderr
              pure (-1, 0, 0)
            else do
              void $ setTextureBlendMode tex Blend.SDL_BLENDMODE_BLEND
              void $ setTextureScaleMode tex SurfaceBind.SDL_SCALEMODE_LINEAR
              let slot = IM.size slots
                  entry = TargetSlot tex needW needH True
              writeIORef (tpSlots tp) (IM.insert slot entry slots)
              pure (slot, needW, needH)

-- | Return a pooled target slot for reuse.
releaseTarget :: TargetPool -> Int -> IO ()
releaseTarget tp slot =
  modifyIORef' (tpSlots tp) (IM.adjust (\s -> s {tsInUse = False}) slot)

-- | Look up the texture of a pooled target slot.
lookupTarget :: TargetPool -> Int -> IO (Maybe (Ptr SDL_Texture))
lookupTarget tp slot = do
  m <- IM.lookup slot <$> readIORef (tpSlots tp)
  pure $ case m of
    Just s | tsTex s /= nullPtr -> Just (tsTex s)
    _ -> Nothing

-- | Bind pooled target @slot@ (>= 0) or @fallbackTarget@ when @slot < 0@,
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
          target = maybe fallbackTarget tsTex mSlot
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
