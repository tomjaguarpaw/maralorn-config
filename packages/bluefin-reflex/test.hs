{-# LANGUAGE Arrows #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Bluefin.Dialog
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex
import Bluefin.Reflex.Dom
import Reflex qualified
import Control.Arrow.Operational
import Relude

app :: (Reflex.Reflex t) => IOE e -> App e t
app io = proc () -> do
  v <- op Prompt -< pure "Hello World!"
  op (Effect (\v -> ReflexAction $ effReader \_ -> effIO io $ putTextLn v)) -< v

op :: inst i o -> Program inst i o
op x = Cmd Id (Inst x) (Pure Id)

main :: IO ()
main = runEff $ \io -> do
 runReflexDomServer
  1234
  (const pass)
  (\r -> do
    let Widget (ReflexAction body) = runApp (app io)
    runEffReader r (void body))
  io
