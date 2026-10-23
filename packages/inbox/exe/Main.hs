module Main (main) where

import Bluefin.Dialog.ReflexDom (runDomDialog)
import Bluefin.Eff (runEff)
import Bluefin.Reflex.Dom (runReflexDomServer)
import Inbox (inboxApp)
import Inbox.Vikunja (vikunjaInbox)
import Relude
import Vikunja (defaultOptions)

main ∷ IO ()
main =
  getArgs >>= \case
    [arg] | Just port ← readMaybe arg → do
      opts ← defaultOptions
      runEff \io → runDomDialog io (runReflexDomServer port) (inboxApp io (pure [vikunjaInbox opts]))
    _ → die "usage: inbox PORT"
