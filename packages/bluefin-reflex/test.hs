{-# LANGUAGE Arrows #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Bluefin.Dialog
import Bluefin.Dialog.ReflexDom
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex
import Bluefin.Compound
import Control.Category
import Control.Arrow hiding (app)
import Bluefin.Reflex.Dom
import Bluefin.Reflex.Widget
import Reflex qualified
import Control.Arrow.Operational
import Relude hiding (Handle, id, (.))

app :: (Reflex.Reflex t) => IOE e -> App e t
app io = proc () -> do
  id -< "x"
  effect (liftEff . effIO io . putTextLn) <<< op Prompt -< "Hello World"
  void $ op Prompt -< "You have won!"

effect :: (∀ h. Handle (h t) ⇒ i → ReflexAction h t e o) -> Program (Cmd e t) i o
effect = \v -> op $ Effect v

main :: IO ()
main = runEff  \io -> runDomDialog io (runReflexDomServer  1234) (app io)
