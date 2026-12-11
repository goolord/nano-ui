{-# OPTIONS_HADDOCK not-home #-}

-- | Upload the core image atlas to SDL or Direct3D 11 textures and manage
-- their native lifetime.
module NanoUI.Sdl.Internal.Image
  ( ImageAtlas
  , newImageAtlas
  , destroyImageAtlas
  , syncImageAtlas
  , syncImageAtlasD3d11
  , lookupImage
  , lookupImageD3d11
  )
where

import Control.Exception (mask_)
import Control.Monad (unless, void)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Word (Word8)
import Foreign.ForeignPtr (ForeignPtr, withForeignPtr)
import Foreign.Marshal.Utils (with)
import Foreign.Ptr (Ptr, castPtr, nullPtr, plusPtr)
import NanoUI.Sdl.Internal.D3D11 (d3d11CreateTexture, d3d11DestroyTexture, d3d11UpdateTexture)
import NanoUI.Sdl.Internal.Error (withSdlError)
import NanoUI.Backend (AtlasUpload (..), Context, atlasChanges, atlasTextureId)
import SDL3.Sys.Bindgen.Blendmode (sDL_BLENDMODE_BLEND)
import SDL3.Sys.Bindgen.Pixels qualified as Pixels
import SDL3.Sys.Bindgen.Rect (SDL_Rect (..))
import SDL3.Sys.Bindgen.Render (SDL_Renderer, SDL_Texture)
import SDL3.Sys.Bindgen.Render qualified as Render
import SDL3.Sys.Bindgen.Runtime.PtrConst qualified as PtrConst
import SDL3.Sys.Render (createTextureSafe, destroyTexture, setTextureBlendMode, updateTextureSafe)
import System.IO (hPutStrLn, stderr)

-- | The native texture of a context's image atlas. A texture and its metadata
-- have one lifetime; publish them together. The second field is the atlas
-- generation whose upload failed (0 for none): that generation is not
-- uploaded again, so a texture the backend will not make is asked for, and
-- reported, once rather than every frame.
data ImageAtlas = ImageAtlas !(IORef (Maybe AtlasTexture)) !(IORef Int)

data AtlasTexture = AtlasTexture
  { atTexture :: !(Ptr SDL_Texture)
  , atD3d :: !(Ptr ())
  , atGeneration :: !Int
  }

data AtlasBackend = AtlasBackend
  { abGet :: !(AtlasTexture -> Ptr ())
  , abPack :: !(Ptr () -> Int -> AtlasTexture)
  , abCreate :: !(Int -> Int -> IO (Ptr ()))
  , abUpdate :: !(Ptr () -> Int -> Int -> Int -> Int -> Ptr Word8 -> Int -> IO Bool)
  , abDestroy :: !(Ptr () -> IO ())
  , abCreateName :: !String
  , abUpdateName :: !String
  , abFormatErr :: !(String -> IO String)
  }

-- | An atlas with no texture yet; the first 'syncImageAtlas' makes one.
newImageAtlas :: IO ImageAtlas
newImageAtlas = ImageAtlas <$> newIORef Nothing <*> newIORef 0

-- | Destroy the texture, if any, and forget a failed upload, so the next
-- 'syncImageAtlas' makes and fills a new texture.
destroyImageAtlas :: ImageAtlas -> IO ()
destroyImageAtlas (ImageAtlas ref failed) = mask_ (publish ref Nothing) >> writeIORef failed 0

-- | Make a texture (or none) the atlas's, and destroy the one it replaces.
publish :: IORef (Maybe AtlasTexture) -> Maybe AtlasTexture -> IO ()
publish ref new = atomicModifyIORef' ref (new,) >>= mapM_ freeAtlasTex
  where
    freeAtlasTex at = do
      unless (atTexture at == nullPtr) $ destroyTexture (atTexture at)
      unless (atD3d at == nullPtr) $ d3d11DestroyTexture (atD3d at)

-- | Bring the SDL texture up to the context's image atlas. Pixels written in
-- place since the last upload go up as those rects only; a new texture is
-- made and filled when the atlas was resized, or there is none yet. A
-- generation whose upload failed is reported on stderr once and left until
-- the atlas changes again.
syncImageAtlas :: Ptr SDL_Renderer -> ImageAtlas -> Context -> IO ()
syncImageAtlas ren atlas ctx = syncAtlasWith atlas ctx (sdlAtlasBackend ren)

-- | Bring the Direct3D 11 texture up to the context's image atlas, mirroring
-- 'syncImageAtlas' with partial 'd3d11UpdateTexture' uploads and full rebuilds
-- when the atlas grows.
syncImageAtlasD3d11 :: Ptr () -> ImageAtlas -> Context -> IO ()
syncImageAtlasD3d11 d3d atlas ctx = syncAtlasWith atlas ctx (d3dAtlasBackend d3d)

{-# INLINE syncAtlasWith #-}
syncAtlasWith :: ImageAtlas -> Context -> AtlasBackend -> IO ()
syncAtlasWith (ImageAtlas ref failed) ctx backend = do
  old <- readIORef ref
  changes <- atlasChanges ctx (maybe 0 atGeneration old)
  case changes of
    Nothing -> pure ()
    Just change -> applyAtlasChange ref failed old change backend

{-# NOINLINE applyAtlasChange #-}
applyAtlasChange ::
  IORef (Maybe AtlasTexture) ->
  IORef Int ->
  Maybe AtlasTexture ->
  (Int, Int, ForeignPtr Word8, Int, AtlasUpload) ->
  AtlasBackend ->
  IO ()
applyAtlasChange ref failed old (w, h, pixels, gen, upload) backend = do
  failedGen <- readIORef failed
  unless (gen == failedGen) $ case (upload, old) of
    (AtlasRegions rects, Just at) | abGet backend at /= nullPtr -> do
      ok <- updateRegionsWith backend (abGet backend at) w pixels rects
      -- A failed update leaves the texture behind, so fill a new one.
      if ok
        then writeIORef ref (Just at {atGeneration = gen})
        else uploadAtlasWith backend ref failed w h pixels gen
    _ -> uploadAtlasWith backend ref failed w h pixels gen

updateRegionsWith :: AtlasBackend -> Ptr () -> Int -> ForeignPtr Word8 -> [(Int, Int, Int, Int)] -> IO Bool
updateRegionsWith backend tex w pixels rects =
  withForeignPtr pixels $ \ptr ->
    and <$> mapM (update ptr) rects
  where
    update ptr (x, y, rw, rh) =
      abUpdate backend tex x y rw rh (ptr `plusPtr` ((y * w + x) * 4)) (w * 4)

uploadAtlasWith ::
  AtlasBackend -> IORef (Maybe AtlasTexture) -> IORef Int -> Int -> Int -> ForeignPtr Word8 -> Int -> IO ()
uploadAtlasWith backend ref failed w h pixels gen = mask_ $ do
  tex <- abCreate backend w h
  if tex == nullPtr
    then giveUp (abCreateName backend)
    else do
      uploaded <- updateRegionsWith backend tex w pixels [(0, 0, w, h)]
      if uploaded
        then publish ref (Just (abPack backend tex gen)) >> writeIORef failed 0
        else giveUp (abUpdateName backend) >> abDestroy backend tex
  where
    giveUp call = do
      writeIORef failed gen
      msg <- abFormatErr backend ("nano-ui: " ++ call ++ " failed for the " ++ show w ++ "x" ++ show h ++ " image atlas; images will not draw until it changes")
      hPutStrLn stderr msg

sdlAtlasBackend :: Ptr SDL_Renderer -> AtlasBackend
sdlAtlasBackend ren =
  AtlasBackend
    { abGet = castPtr . atTexture
    , abPack = \p gen -> AtlasTexture (castPtr p) nullPtr gen
    , abCreate = \w h -> do
        tex <- createTextureSafe ren Pixels.SDL_PIXELFORMAT_RGBA32 Render.SDL_TEXTUREACCESS_STATIC (fromIntegral w) (fromIntegral h)
        unless (tex == nullPtr) $ void (setTextureBlendMode tex (fromIntegral sDL_BLENDMODE_BLEND))
        pure (castPtr tex)
    , abUpdate = \tex x y rw rh ptr pitch ->
        with (SDL_Rect (fromIntegral x) (fromIntegral y) (fromIntegral rw) (fromIntegral rh)) $ \rp ->
          updateTextureSafe
            (castPtr tex)
            (PtrConst.unsafeFromPtr rp)
            (PtrConst.unsafeFromPtr (castPtr ptr))
            (fromIntegral pitch)
    , abDestroy = destroyTexture . castPtr
    , abCreateName = "SDL_CreateTexture"
    , abUpdateName = "SDL_UpdateTexture"
    , abFormatErr = withSdlError
    }

d3dAtlasBackend :: Ptr () -> AtlasBackend
d3dAtlasBackend d3d =
  AtlasBackend
    { abGet = atD3d
    , abPack = \p gen -> AtlasTexture nullPtr p gen
    , abCreate = \w h -> d3d11CreateTexture d3d (fromIntegral w) (fromIntegral h) 0
    , abUpdate = \tex x y rw rh ptr pitch ->
        (/= 0)
          <$> d3d11UpdateTexture
            d3d
            tex
            (fromIntegral x)
            (fromIntegral y)
            (fromIntegral rw)
            (fromIntegral rh)
            ptr
            (fromIntegral pitch)
    , abDestroy = d3d11DestroyTexture
    , abCreateName = "nano_ui_d3d11_create_texture"
    , abUpdateName = "nano_ui_d3d11_update_texture"
    , abFormatErr = pure
    }

-- | The texture for a texture id, or null for one that is not the image
-- atlas's or an atlas not uploaded yet.
lookupImage :: ImageAtlas -> Int -> IO (Ptr SDL_Texture)
lookupImage (ImageAtlas ref _) tid
  | tid == atlasTextureId = maybe nullPtr atTexture <$> readIORef ref
  | otherwise = pure nullPtr

-- | The Direct3D 11 texture for a texture id, or null when not uploaded yet.
lookupImageD3d11 :: ImageAtlas -> Int -> IO (Ptr ())
lookupImageD3d11 (ImageAtlas ref _) tid
  | tid == atlasTextureId = maybe nullPtr atD3d <$> readIORef ref
  | otherwise = pure nullPtr
