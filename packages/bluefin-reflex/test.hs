{-# LANGUAGE Arrows #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Bluefin.Dialog
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex
import Bluefin.Compound
import Control.Arrow hiding (app)
import Bluefin.Reflex.Dom
import Reflex qualified
import Control.Arrow.Operational
import Relude hiding (Handle)

app :: (Reflex.Reflex t) => IOE e -> App e t
app io = proc () -> do
  y <- arr id -< "x"
  v <- op Prompt -< pure "Hello World!"
  effect (liftEff . effIO io . putTextLn) -< v

effect :: (∀ h. Handle (h t) ⇒ i → ReflexAction h t e o) -> Program (Cmd e t) i o
effect = \v -> op $ Effect v

main :: IO ()
main = runEff $ \io -> do
 runReflexDomServer
  1234
  (const pass)
  (\r -> do
    let Widget (ReflexAction body) = runApp (app io)
    runEffReader r (void body))
  io
