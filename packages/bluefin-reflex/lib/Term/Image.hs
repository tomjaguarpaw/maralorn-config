module Term.Image (showImage, placeImage, pngHeight) where

import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Relude

-- | Show a PNG at the cursor and move the cursor below it.
showImage ∷ ByteString → IO ()
showImage = transmit "f=100,a=T"

-- | Show a PNG at the cursor and leave the cursor where it is.
placeImage ∷ ByteString → IO ()
placeImage = transmit "f=100,a=T,C=1"

transmit ∷ ByteString → ByteString → IO ()
transmit keys png = do
  let allChunks = chunks (B64.encode png)
      lastIdx = length allChunks - 1
      output = mconcat (zipWith mkChunk [0 ..] allChunks)
      mkChunk i c
        | lastIdx == 0 = "\ESC_G" <> keys <> ";" <> c <> "\ESC\\"
        | i == 0 = "\ESC_G" <> keys <> ",m=1;" <> c <> "\ESC\\"
        | i == lastIdx = "\ESC_Gm=0;" <> c <> "\ESC\\"
        | otherwise = "\ESC_Gm=1;" <> c <> "\ESC\\"
  BS.hPutStr stdout output
  hFlush stdout

-- | The pixel height in a PNG's header, or 'Nothing' if the bytes are no PNG.
--
-- >>> pngHeight "\137PNG\r\n\SUB\n\0\0\0\rIHDR\0\0\1\0\0\0\2\1"
-- Just 513
pngHeight ∷ ByteString → Maybe Int
pngHeight png
  | BS.take 8 png == "\137PNG\r\n\SUB\n" && BS.length png >= 24 =
      Just (BS.foldl' (\acc b → acc * 256 + fromIntegral b) 0 (BS.take 4 (BS.drop 20 png)))
  | otherwise = Nothing

chunks ∷ ByteString → [ByteString]
chunks bs
  | BS.null bs = []
  | otherwise = let (a, b) = BS.splitAt 4096 bs in a : chunks b
