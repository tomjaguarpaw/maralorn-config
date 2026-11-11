module Main (main) where

import Bluefin.Dialog.Html (runHtmlDialog, runHtmlWindow)
import Bluefin.Dialog.Term (runTermDialog)
import Bluefin.Eff (runEff)
import Data.Time (getZonedTime)
import Inbox (Menu (..), MenuEntry (..), Queue (..), inboxApp)
import Inbox.DayPlan (dayMenu, newTodo)
import Inbox.Habitica (habiticaTodoItems)
import Inbox.Mail (Folder (..), Links (..), MailQueue (..), Pass (..), mailQueue)
import Inbox.Reviews (reviewQueue)
import Inbox.Vikunja (vikunjaInboxItems, vikunjaUnsorted)
import Inbox.WorkMode (WorkMode (..), fetchWorkMode)
import Inbox.Worker (withWorker)
import Network.Wreq (Options)
import Relude
import StatusScript.DayPlan.Files (Config, readConfig)
import StatusScript.Modules.GitHub (reviewsWanted, workingHours)
import Vikunja (defaultOptions)

main ∷ IO ()
main =
  getArgs >>= \case
    [] → do
      opts ← defaultOptions
      cfg ← readConfig
      withWorker \worker → runEff \io → runTermDialog io (inboxApp io worker (queues Listed opts cfg) (menu opts cfg (queues Listed opts cfg)))
    ["--window"] → do
      opts ← defaultOptions
      cfg ← readConfig
      withWorker \worker → runEff \io → runHtmlWindow io "inbox" (inboxApp io worker (queues Clickable opts cfg) (menu opts cfg (queues Clickable opts cfg)))
    [arg] | Just port ← readMaybe arg → do
      opts ← defaultOptions
      cfg ← readConfig
      withWorker \worker → runEff \io → runHtmlDialog io port (inboxApp io worker (queues Clickable opts cfg) (menu opts cfg (queues Clickable opts cfg)))
    _ → die "usage: inbox [PORT | --window]"

menu ∷ Options → Maybe Config → IO [Queue] → IO Menu
menu opts cfg queueList = case cfg of
  Just config → dayMenu opts config queueList
  Nothing →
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
--   then the read pass, then the Vikunja inbox, then the unsortiert Vikunja tasks,
--   then the GitHub review requests when status-script would show them.
queues ∷ Links → Options → Maybe Config → IO [Queue]
queues linkMode opts cfg = do
  mode ← fetchWorkMode
  now ← getZonedTime
  pure $
    [mailQueue opts cfg linkMode mode selection queue | selection ← [Unread, Read], queue ← mailQueues]
      <> [ MkQueue
             { name = "Inbox"
             , unread = False
             , fetch = (<>) <$> vikunjaInboxItems opts cfg <*> maybe (pure mempty) habiticaTodoItems cfg
             }
         , vikunjaUnsorted opts cfg
         ]
      <> [reviewQueue linkMode | reviewsWanted mode (workingHours now)]
