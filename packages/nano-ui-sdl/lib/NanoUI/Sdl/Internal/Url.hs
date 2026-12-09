{-# OPTIONS_HADDOCK not-home #-}

-- | Open a URL with the platform's default handler.
module NanoUI.Sdl.Internal.Url
  ( openUrl
  , encodeUrl
  , stripFileFragment
  ) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.Char (chr, isAlphaNum, isHexDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import SDL3.Sys.Bindgen.Runtime.PtrConst qualified as PtrConst
import SDL3.Sys.Misc qualified as SDL

-- | Open a URL with the platform's default application, such as a browser or
-- mail client. Call from the application's main thread.
--
-- The call is a safe foreign call: on Windows the shell can send messages to
-- this program's windows while it starts the handler, and a window
-- procedure that runs Haskell (the resize watch, the hit test) must not be
-- entered from inside an unsafe call.
--
-- Characters outside RFC 3986 (spaces, @<@, @>@, @|@, non-ASCII bytes, and
-- brackets outside an IPv6 authority) are percent-encoded before calling
-- @SDL_OpenURL@: macOS's @CFURLCreateWithBytes@ rejects unencoded bytes with
-- @NULL@, which SDL's @CFRelease@ does not guard against. If opening a
-- @file:\/\/@ URL with a @#fragment@ fails (as macOS Launch Services can do
-- for local HTML anchors), retries once with the fragment removed.
--
-- The string goes to the platform unchecked: a @file:@ URL opens a local
-- file, and on Windows a path to a program runs it. Before opening a URL
-- from content the application does not control, such as a link in a
-- Markdown document, check that its scheme is one it means to allow
-- (@http@, @https@, @mailto@).
openUrl :: Text -> IO Bool
openUrl url
  | T.null (T.strip url) = pure False
  | otherwise = do
      let encoded = encodeUrl url
      ok <- openEncoded encoded
      if ok
        then pure True
        else case stripFileFragment encoded of
          Just base -> openEncoded base
          Nothing -> pure False
  where
    openEncoded bs = BS.useAsCString bs (SDL.openURLSafe . PtrConst.unsafeFromPtr)

-- | Percent-encode bytes that are not valid RFC 3986 URI characters while
-- preserving existing @%XX@ escapes and IPv6 brackets in the authority.
encodeUrl :: Text -> ByteString
encodeUrl url = BL.toStrict (B.toLazyByteString (go 0))
  where
    bs = TE.encodeUtf8 url
    len = BS.length bs
    -- Authority lies between "://" and the next '/', '?', or '#'.
    (authStart, authEnd) = case BS.breakSubstring "://" bs of
      (scheme, rest)
        | not (BS.null rest) && not (BS.null scheme) ->
            let start = BS.length scheme + 3
                after = BS.drop start bs
                authLen = BS.length (BS.takeWhile (\w -> w /= 0x2F && w /= 0x3F && w /= 0x23) after)
             in (start, start + authLen)
      _ -> (0, 0)
    go !i
      | i >= len = mempty
      | otherwise =
          let !b = BS.index bs i
           in if b == 0x25 && i + 2 < len && isHexByte (BS.index bs (i + 1)) && isHexByte (BS.index bs (i + 2))
                then B.word8 b <> B.word8 (BS.index bs (i + 1)) <> B.word8 (BS.index bs (i + 2)) <> go (i + 3)
                else
                  if isValidUriByte (i >= authStart && i < authEnd) b
                    then B.word8 b <> go (i + 1)
                    else B.word8 0x25 <> B.word8 (hexUpper (b `shiftR` 4)) <> B.word8 (hexUpper (b .&. 0x0F)) <> go (i + 1)

-- | Strip the @#fragment@ from a @file:\/\/@ URL, or 'Nothing' if it is not a
-- @file:\/\/@ URL with a fragment.
stripFileFragment :: ByteString -> Maybe ByteString
stripFileFragment bs
  | isFileScheme && BS.elem 0x23 bs = Just (BS.takeWhile (/= 0x23) bs)
  | otherwise = Nothing
  where
    isFileScheme = BS.length bs >= 7 && BS.map lowerAscii (BS.take 7 bs) == "file://"
    lowerAscii w
      | w >= 0x41 && w <= 0x5A = w + 0x20
      | otherwise = w

isHexByte :: Word8 -> Bool
isHexByte w = w < 128 && isHexDigit (chr (fromIntegral w))

hexUpper :: Word8 -> Word8
hexUpper n = if n < 10 then 0x30 + n else 0x41 + (n - 10)

isValidUriByte :: Bool -> Word8 -> Bool
isValidUriByte inAuth w
  | w >= 128 = False
  | isAlphaNum c = True
  | inAuth && (c == '[' || c == ']') = True
  | otherwise = c `elem` ("-._~:/?#@!$&'()*+,;=" :: String)
  where
    c = chr (fromIntegral w)
