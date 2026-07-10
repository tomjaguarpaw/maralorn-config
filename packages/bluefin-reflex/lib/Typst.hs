module Typst (typstPNG, typstSVG) where

import Data.ByteString.Lazy qualified as LBS
import Language.Haskell.TH.Syntax (bindCode, liftTyped)
import Relude
import System.Process.Typed (byteStringInput, proc, readProcessStdout_, setStdin)

typstHeader ∷ Text
typstHeader = $$(bindCode (liftIO $ decodeUtf8 <$> readFileBS "lib/typst-header.typ") liftTyped)

typst ∷ [String] → Text → IO ByteString
typst = \args input → do
  let document ∷ Text = unlines [typstHeader, input]
  let pc =
        setStdin (byteStringInput (LBS.fromStrict (encodeUtf8 document))) $
          proc "typst" $
            "compile" : ["--root", "/"] <> args <> ["-", "-"]
  LBS.toStrict <$> readProcessStdout_ pc

typstPNG ∷ Text → IO ByteString
typstPNG = typst ["--format", "png", "--ppi", "96"]

typstSVG ∷ Text → IO Text
typstSVG = fmap decodeUtf8 <$> typst ["--format", "svg"]
