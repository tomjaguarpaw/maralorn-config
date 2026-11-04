module Main (main) where

import Bluefin.Dialog.Html (runHtmlDialog)
import Bluefin.Dialog.Term (runTermDialog)
import Bluefin.Eff (runEff)
import Inbox (Menu (..), MenuEntry (..), Queue (..), inboxApp)
import Inbox.Mail (Folder (..), Links (..), MailQueue (..), Pass (..), mailQueue)
import Inbox.Vikunja (newTodo, vikunjaInboxItems, vikunjaUnsorted)
import Inbox.WorkMode (WorkMode (..), fetchWorkMode)
import Network.Wreq (Options)
import Relude
import Vikunja (defaultOptions)

main ∷ IO ()
main =
  getArgs >>= \case
    [] → do
      opts ← defaultOptions
      runEff \io → runTermDialog io (inboxApp io (queues Listed opts) (menu opts))
    [arg] | Just port ← readMaybe arg → do
      opts ← defaultOptions
      runEff \io → runHtmlDialog io port (inboxApp io (queues Clickable opts) (menu opts))
    _ → die "usage: inbox [PORT]"

menu ∷ Options → IO Menu
menu opts =
  pure
    MkMenu
      { summary = "Inbox"
      , entries = fromList [("Neues Todo", Perform (newTodo opts)), ("Inbox abarbeiten", WorkThrough)]
      }

mailQueues ∷ [MailQueue]
mailQueues =
  [ MkMailQueue
      { name = "E-Mails"
      , folders =
          [ MkFolder{path = "hera/Inbox", archive = "hera/Archiv/unsortiert", spam = "hera/Junk", shownFrom = Holiday}
          , MkFolder{path = "hera/Code", archive = "hera/Archiv/unsortiert", spam = "hera/Junk", shownFrom = Holiday}
          ]
      }
  , MkMailQueue
      { name = "Arbeit-E-Mails"
      , folders =
          [ MkFolder{path = "heilmann/Inbox", archive = "heilmann/Archive", spam = "heilmann/Spam", shownFrom = Available}
          , MkFolder{path = "hera/HS", archive = "hera/Archiv/unsortiert", spam = "hera/Junk", shownFrom = Working}
          ]
      }
  ]

-- | All queues in processing order for the current work mode: the unread pass of every mail queue,
--   then the read pass, then the Vikunja inbox, then the unsortiert Vikunja tasks.
queues ∷ Links → Options → IO [Queue]
queues linkMode opts = do
  mode ← fetchWorkMode
  pure $
    [mailQueue opts linkMode mode selection queue | selection ← [Unread, Read], queue ← mailQueues]
      <> [MkQueue{name = "Inbox", fetch = vikunjaInboxItems opts}, vikunjaUnsorted opts]
