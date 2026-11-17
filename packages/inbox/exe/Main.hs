module Main (main) where

import Bluefin.Dialog.Html (runHtmlDialog, runHtmlWindow)
import Bluefin.Dialog.Term (runTermDialog)
import Bluefin.Eff (runEff)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (ZonedTime (..), getZonedTime)
import Inbox (Action (..), Focus (..), Menu (..), MenuEntry (..), Queue (..), attempt, inboxApp, typstText)
import Inbox.Mail (Folder (..), Links (..), ListedQueue (..), MailQueue (..), Pass (..), listQueue, mailQueue, mailRefs)
import Inbox.Reviews (reviewQueue)
import Inbox.Vikunja (newTodo, vikunjaInboxItems, vikunjaKey, vikunjaUnsorted)
import Inbox.WorkMode (WorkMode (..), fetchWorkMode)
import Inbox.Worker (withWorker)
import Network.Wreq (Options)
import Relude
import StatusScript.Matrix
  ( ChecklistRef (..)
  , ContextConfig (..)
  , Finish (..)
  , Horizon (..)
  , MatrixConfig (..)
  , MatrixItem (..)
  , MatrixOptions (..)
  , fetchMatrix
  , fetchVisible
  , habiticaDailyItems
  , habiticaQueue
  , nowAndNext
  , queueContext
  , readMatrixConfig
  , toggleContext
  )
import StatusScript.Modules.GitHub (getToken)
import StatusScript.Modules.Habitica (completeTodo, habiticaOptions, habiticaUserId, tickChecklistItem)
import Vikunja (defaultOptions)
import Vikunja qualified

main ∷ IO ()
main =
  getArgs >>= \case
    [] → do
      (opts, config) ← setup
      withWorker \worker → runEff \io →
        runTermDialog
          io
          (inboxApp io worker (queues config Listed opts) (loadingMenu config opts) (menu config opts (queues config Listed opts)))
    ["--window"] → do
      (opts, config) ← setup
      withWorker \worker → runEff \io →
        runHtmlWindow
          io
          "inbox"
          (inboxApp io worker (queues config Listed opts) (loadingMenu config opts) (menu config opts (queues config Listed opts)))
    [arg] | Just port ← readMaybe arg → do
      (opts, config) ← setup
      withWorker \worker → runEff \io →
        runHtmlDialog
          io
          port
          ( inboxApp
              io
              worker
              (queues config Clickable opts)
              (loadingMenu config opts)
              (menu config opts (queues config Clickable opts))
          )
    _ → die "usage: inbox [PORT | --window]"
 where
  setup = (,) <$> defaultOptions <*> readMatrixConfig

-- | The menu entries that need nothing loaded, shown at once.
actions ∷ MatrixConfig → Options → Seq (Text, MenuEntry)
actions config opts =
  fromList
    [ ("Neues Todo", Perform (newTodo opts))
    , ("Inbox abarbeiten", WorkThrough)
    ,
      ( "Kontexte"
      , Perform (Load (fetchVisible config <&> \visible → Choose "Kontexte" (fromList (toggle visible <$> config.contexts))))
      )
    ]
 where
  toggle visible context =
    (context.name <> if context.key `Set.member` visible then " ausblenden" else " einblenden", Act (toggleContext context))

-- | Shown until 'menu' has loaded.
loadingMenu ∷ MatrixConfig → Options → Menu
loadingMenu config opts = MkMenu{summary = const "*Jetzt:* wird geladen …", entries = actions config opts, listed = mempty}

-- | The start screen: what to do now and the next few items, a table of how much waits in each
--   visible context, then the actions, among them marking the current item done where it comes from.
--   Skipping the current item hides it until the inbox is closed or “Übersprungene zurücksetzen” is
--   chosen; the result gives the menu for the titles hidden with „Überspringen“.
menu ∷ MatrixConfig → Options → IO [Queue] → IO (Set Text → Menu)
menu config opts queueList = do
  visible ← fetchVisible config
  habitica ← habiticaOptions =<< habiticaUserId
  github ← getToken
  (items, problems) ← fetchMatrix config MkMatrixOptions{vikunja = opts, habitica, github}
  names ← either (const []) (fmap (.name)) <$> attempt queueList
  pure \hidden →
    let current = filter ((`Set.notMember` hidden) . (.title)) (nowAndNext config visible items)
        now = listToMaybe current
        skip = now <&> \item → ("Überspringen", Hide item.title)
        shown = [(index, context) | (index, context) ← zip [0 ..] config.contexts, context.key `Set.member` visible]
        taskContexts = Map.fromList [(vikunjaKey n, item.context) | item ← items, Just (VikunjaDone n) ← [item.finish]]
        finishing = \case
          VikunjaDone n →
            Vikunja.fetchTask opts n >>= traverse_ \(value, task) → Vikunja.ensureChange opts task Vikunja.markDone value
          HabiticaScore todoId → completeTodo habitica todoId
          HabiticaTick checklist → tickChecklistItem habitica checklist.task checklist.item
        focus = do
          item ← now
          queue ← habiticaQueue item
          guard (queue `elem` names)
          finish ← finishing <$> item.finish
          pure ("Aufgabe abarbeiten", WorkOn MkFocus{queue, title = item.title, finish})
        done = do
          item ← now
          finish ← finishing <$> item.finish
          pure ("Erledigt: " <> item.title, Finish item.title finish)
     in MkMenu
          { summary = matrixSummary config shown items current problems taskContexts
          , entries =
              fromList (maybeToList focus <> maybeToList done <> maybeToList skip) <> actions config opts
          , listed = Set.fromList ((.title) <$> nowAndNext config visible items)
          }

matrixSummary
  ∷ MatrixConfig
  → [(Int, ContextConfig)]
  → [MatrixItem]
  → [MatrixItem]
  -- ^ What to do now, then what comes after it.
  → [Text]
  → Map Text Int
  -- ^ Tree context by 'Item.key', of the Vikunja tasks in the matrix.
  → [(Text, Text)]
  → Text
matrixSummary config shown items current problems taskContexts pending =
  Text.intercalate "\n\n" . catMaybes $
    [ Just ("*Jetzt:* " <> maybe "Nichts zu tun" (typstText . (.title)) (listToMaybe current))
    , if null next
        then Nothing
        else Just (Text.intercalate "\n" ("*Danach:*" : ["- " <> typstText item.title | item ← next]))
    , Just table
    , if null problems
        then Nothing
        else Just (Text.intercalate "\n" ("*Probleme:*" : ["- " <> typstText problem | problem ← problems]))
    ]
 where
  next = take 3 (drop 1 current)
  table =
    "#table(columns: "
      <> show (length shown + 1)
      <> ", "
      <> Text.intercalate
        ", "
        (cell "" : [cell ("*" <> typstText context.name <> "*") | (_, context) ← shown] <> concatMap row rows)
      <> ")"
  cell content = "[" <> content <> "]"
  row (label, count) = cell label : [cell (show (count index)) | (index, _) ← shown]
  matrixCount horizon index = length [() | item ← items, item.horizon == horizon, item.context == index]
  inboxCount index = length [() | (queue, key) ← pending, (Map.lookup key taskContexts <|> queueContext config queue) == Just index]
  rows =
    [ ("Doing", matrixCount Doing)
    , ("Heute", matrixCount Today)
    , ("Morgen", matrixCount Tomorrow)
    , ("Diese Woche", matrixCount ThisWeek)
    , ("Nächste Woche", matrixCount NextWeek)
    , ("Backlog", matrixCount Backlog)
    , ("Inbox", inboxCount)
    ]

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
--   then the read pass of those a Habitica daily names right now, then the Vikunja inbox, then the
--   unsortiert Vikunja tasks, then the GitHub review requests while a Habitica daily names them.
--   A daily names a queue as 'habiticaQueue' says; when Habitica cannot be read, every queue
--   counts as named.
queues ∷ MatrixConfig → Links → Options → IO [Queue]
queues config linkMode opts = do
  mode ← fetchWorkMode
  now ← getZonedTime
  listed ← traverse listQueue mailQueues
  named ← attempt do
    habitica ← habiticaOptions =<< habiticaUserId
    mapMaybe habiticaQueue <$> habiticaDailyItems config (zonedTimeZone now) (zonedTimeToLocalTime now) habitica
  let offered name = either (const True) (elem name) named
  pure $
    [ mailQueue opts linkMode mode selection queue
    | selection ← [Unread, Read]
    , queue ← listed
    , selection == Unread || offered queue.name
    ]
      <> [ MkQueue
             { name = "Inbox"
             , unread = False
             , fetch = vikunjaInboxItems opts
             }
         , vikunjaUnsorted opts
         ]
      <> [reviews | let reviews = reviewQueue linkMode (mailRefs mode listed), offered reviews.name]
