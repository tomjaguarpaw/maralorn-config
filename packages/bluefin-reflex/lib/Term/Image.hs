module Term.Image (showImage) where

import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Relude

showImage ∷ ByteString → IO ()
showImage png = do
  let allChunks = chunks (B64.encode png)
      lastIdx = length allChunks - 1
      output = mconcat (zipWith mkChunk [0 ..] allChunks)
      mkChunk i c
        | lastIdx == 0 = "\ESC_Gf=100,a=T;" <> c <> "\ESC\\"
        | i == 0 = "\ESC_Gf=100,a=T,m=1;" <> c <> "\ESC\\"
        | i == lastIdx = "\ESC_Gm=0;" <> c <> "\ESC\\"
        | otherwise = "\ESC_Gm=1;" <> c <> "\ESC\\"
  BS.hPutStr stdout output
  hFlush stdout

chunks ∷ ByteString → [ByteString]
chunks bs
  | BS.null bs = []
  | otherwise = let (a, b) = BS.splitAt 4096 bs in a : chunks b
