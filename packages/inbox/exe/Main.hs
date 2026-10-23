module Main (main) where

import Bluefin.Dialog.ReflexDom (runDomDialog)
import Bluefin.Eff (runEff)
import Bluefin.Reflex.Dom (runReflexDomServer)
import Inbox (Queue, inboxApp)
import Inbox.Mail (Folder (..), Pass (..), mailQueue, startSync)
import Inbox.Vikunja (vikunjaInbox)
import Inbox.WorkMode (WorkMode (..), fetchWorkMode)
import Network.Wreq (Options)
import Relude
import Vikunja (defaultOptions)

main ∷ IO ()
main =
  getArgs >>= \case
    [arg] | Just port ← readMaybe arg → do
      opts ← defaultOptions
      requestSync ← startSync
      runEff \io → runDomDialog io (runReflexDomServer port) (inboxApp io (queues requestSync opts))
    _ → die "usage: inbox PORT"

mailFolders ∷ [Folder]
mailFolders =
  [ MkFolder
      { name = "Arbeit: Mail"
      , path = "heilmann/Inbox"
      , archive = "heilmann/Archive"
      , spam = "heilmann/Spam"
      , shownFrom = Available
      }
  , MkFolder
      { name = "Arbeit: GitHub"
      , path = "hera/HS"
      , archive = "hera/Archiv/unsortiert"
      , spam = "hera/Junk"
      , shownFrom = Working
      }
  , MkFolder
      { name = "Privat: Code"
      , path = "hera/Code"
      , archive = "hera/Archiv/unsortiert"
      , spam = "hera/Junk"
      , shownFrom = Holiday
      }
  , MkFolder
      { name = "Privat: Inbox"
      , path = "hera/Inbox"
      , archive = "hera/Archiv/unsortiert"
      , spam = "hera/Junk"
      , shownFrom = Holiday
      }
  ]

-- | All queues in processing order for the current work mode: every shown mail folder
--   unread, then every shown mail folder read, then the Vikunja inbox.
queues ∷ IO () → Options → IO [Queue]
queues requestSync opts = do
  mode ← fetchWorkMode
  let shown = filter (\folder → folder.shownFrom <= mode) mailFolders
  pure $ [mailQueue requestSync selection folder | selection ← [Unread, Read], folder ← shown] <> [vikunjaInbox opts]
