module Main (main) where

import Bluefin.Dialog.ReflexDom (runDomDialog)
import Bluefin.Eff (runEff)
import Bluefin.Reflex.Dom (runReflexDomServer)
import Inbox (inboxApp)
import Relude

main ∷ IO ()
main =
  getArgs >>= \case
    [arg] | Just port ← readMaybe arg → runEff \io → runDomDialog io (runReflexDomServer port) (inboxApp io [])
    _ → die "usage: inbox PORT"
