{-# LANGUAGE Arrows #-}

module Main (main) where

import Bluefin.Dialog (Dialog, Visible (..), effectIO)
import Bluefin.Dialog.Html (runHtmlDialog, runHtmlWindow)
import Bluefin.Dialog.Term (runTermDialog)
import Bluefin.Eff (runEff)
import Bluefin.IO (IOE)
import Control.Arrow (returnA)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (ZonedTime (..), getZonedTime, zonedTimeToLocalTime)
import GitHub (Issue)
import Inbox
  ( Action (..)
  , Focus (..)
  , Item
  , Loaded
  , Menu (..)
  , MenuEntry (..)
  , Queue (..)
  , Scope (..)
  , Store (..)
  , inboxApp
  , typstText
  )
import Inbox.Issues (discussQueue, reviewQueue)
import Inbox.Mail
  ( Folder (..)
  , Links (..)
  , MailQueue (..)
  , Pass (..)
  , Thread
  , keepListed
  , listMail
  , mailQueue
  , mailRefs
  , watchMail
  )
import Inbox.Source (Source (..), source, sourceWith)
import Inbox.Vikunja (newTodo, vikunjaInboxItems, vikunjaKey, vikunjaUnsortedItems)
import Inbox.Worker (withWorker)
import Network.Wreq (Options)
import Reflex (Dynamic, Reflex, constDyn)
import Relude
import StatusScript.Matrix
  ( ChecklistRef (..)
  , ContextConfig (..)
  , Finish (..)
  , Horizon (..)
  , MatrixConfig (..)
  , MatrixItem (..)
  , MatrixOptions (..)
  , Source (FromHabiticaDaily)
  , fetchMatrix
  , fetchVisible
  , habiticaDailyItems
  , habiticaQueue
  , nowAndNext
  , queueContext
  , readMatrixConfig
  , setContext
  )
import StatusScript.Mode (WorkMode (..), setWorkMode, workModeNow, workModeOption)
import StatusScript.Modules.GitHub (discussRequests, getToken, reviewRequests)
import StatusScript.Modules.Habitica (completeDaily, completeTodo, habiticaOptions, habiticaUserId, tickChecklistItem)
import Vikunja (defaultOptions)
import Vikunja qualified

main ∷ IO ()
main =
  getArgs >>= \case
    [] → do
      (opts, config) ← setup
      withWorker \worker → runEff \io →
        runTermDialog io (inboxApp io worker (store io (constDyn Visible) config Listed opts) (loadingMenu opts))
    ["--window"] → do
      (opts, config) ← setup
      withWorker \worker → runEff \io →
        runHtmlWindow io "inbox" (inboxApp io worker (store io (constDyn Visible) config Listed opts) (loadingMenu opts))
    [arg] | Just port ← readMaybe arg → do
      (opts, config) ← setup
      withWorker \worker → runEff \io →
        runHtmlDialog io port \visible → inboxApp io worker (store io visible config Clickable opts) (loadingMenu opts)
    _ → die "usage: inbox [PORT | --window]"
 where
  setup = (,) <$> defaultOptions <*> readMatrixConfig

-- | The menu entries that need nothing loaded, shown at once.
actions ∷ Options → Seq (Text, MenuEntry)
actions opts =
  fromList
    [ ("Neues Todo", Perform (newTodo opts))
    , ("Inbox abarbeiten", WorkThrough Urgent)
    , ("Alles abarbeiten", WorkThrough Full)
    ]

-- | Shown until 'menu' has loaded.
loadingMenu ∷ Options → Menu
loadingMenu opts = MkMenu{summary = const "*Jetzt:* wird geladen …", entries = actions opts, listed = mempty, foci = []}

-- | The start screen: what to do now and the next few items, a table of how much waits in each
--   visible context, headed by the work mode, then the actions, a switch per context and a button for each other work mode,
--   among them marking the current item done where it comes from. Skipping the current item hides
--   it until the inbox is closed or “Übersprungene zurücksetzen” is chosen; the result gives the
--   menu for the titles hidden with „Überspringen“ and the names of the queues listed now, of which
--   a Habitica daily item must name one to offer its focus entry or be among the menu's foci.
menu ∷ MatrixConfig → Options → IO (Set Text → [Text] → Menu)
menu config opts = do
  workMode ← workModeNow
  visible ← fetchVisible config (fromMaybe Available workMode)
  habitica ← habiticaOptions =<< habiticaUserId
  github ← getToken
  (items, problems) ← fetchMatrix config MkMatrixOptions{vikunja = opts, habitica, github}
  pure \hidden names →
    let current = filter ((`Set.notMember` hidden) . (.title)) (nowAndNext config visible items)
        now = listToMaybe current
        skip = now <&> \item → ("Überspringen", Hide item.title)
        shown = [(index, context) | (index, context) ← zip [0 ..] config.contexts, context.key `Set.member` visible]
        taskContexts = Map.fromList [(vikunjaKey n, item.context) | item ← items, Just (VikunjaDone n) ← [item.finish]]
        finishing item = \case
          VikunjaDone n → Vikunja.changeTask opts n Vikunja.markDone
          HabiticaScore taskId
            | item.source == FromHabiticaDaily → completeDaily habitica taskId
            | otherwise → completeTodo habitica taskId
          HabiticaTick checklist → tickChecklistItem habitica checklist.task checklist.item
        focusFor item = do
          queue ← habiticaQueue item
          guard (queue `elem` names)
          finish ← finishing item <$> item.finish
          pure MkFocus{queue, title = item.title, finish}
        focus = now >>= focusFor <&> \f → ("Aufgabe abarbeiten", WorkOn f)
        contextSwitches =
          fromList
            [ if context.key `Set.member` visible
                then (context.name <> " ausblenden", Perform (Act (setContext context False)))
                else (context.name <> " einblenden", Perform (Act (setContext context True)))
            | context ← config.contexts
            , not context.followsWorkMode
            ]
        workModes = fromList [(workModeOption m, Perform (Act (setWorkMode m))) | m ← universe, Just m /= workMode]
        done = do
          item ← now
          finish ← finishing item <$> item.finish
          pure ("Erledigt", Finish item.title finish)
     in MkMenu
          { summary = matrixSummary config workMode shown items current problems taskContexts
          , entries =
              fromList (maybeToList focus <> maybeToList done <> maybeToList skip) <> actions opts <> contextSwitches <> workModes
          , listed = Set.fromList ((.title) <$> nowAndNext config visible items)
          , foci = mapMaybe focusFor current
          }

matrixSummary
  ∷ MatrixConfig
  → Maybe WorkMode
  -- ^ The work mode, 'Nothing' if Home Assistant did not tell it.
  → [(Int, ContextConfig)]
  → [MatrixItem]
  → [MatrixItem]
  -- ^ What to do now, then what comes after it.
  → [Text]
  → Map Text Int
  -- ^ Tree context by 'Item.key', of the Vikunja tasks in the matrix.
  → [(Text, Text)]
  → Text
matrixSummary config workMode shown items current problems taskContexts pending =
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
        ( cell (maybe "unbekannt" workModeOption workMode)
            : [cell ("*" <> typstText context.name <> "*") | (_, context) ← shown] <> concatMap row rows
        )
      <> ")"
  cell content = "[" <> content <> "]"
  row (label, count) = cell label : [cell (shownCount (count index)) | (index, _) ← shown]
  shownCount = \case
    0 → ""
    n → show n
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
          [ MkFolder{path = "hera/Inbox", archive = "hera/Archiv/unsortiert", spam = "hera/Junk"}
          , MkFolder{path = "hera/Code", archive = "hera/Archiv/unsortiert", spam = "hera/Junk"}
          ]
      }
  , MkMailQueue
      { name = "Arbeit-E-Mails"
      , folders =
          [ MkFolder{path = "heilmann/Inbox", archive = "heilmann/Archive", spam = "heilmann/Spam"}
          , MkFolder{path = "hera/HS", archive = "hera/Archiv/unsortiert", spam = "hera/Junk"}
          ]
      }
  ]

-- | How often every source but mail is loaded again in the background.
pollSeconds ∷ Int
pollSeconds = 60

-- | Every source loads in the background while the dialog is 'Visible'; the queues and the menu
--   follow what has loaded.
store ∷ Reflex t ⇒ IOE e → Dynamic t Visible → MatrixConfig → Links → Options → Dialog e t () (Store t)
store io visible config linkMode opts = proc () → do
  mode ← source io visible pollSeconds (fromMaybe Available <$> workModeNow) ⤙ ()
  named ← source io visible pollSeconds (namedQueues config) ⤙ ()
  mail ← sourceWith io visible Nothing keepListed (listMail mailQueues) ⤙ ()
  effectIO io (watchMail mailQueues) ⤙ mail.reload
  inbox ← source io visible pollSeconds (vikunjaInboxItems opts) ⤙ ()
  unsorted ← source io visible pollSeconds (vikunjaUnsortedItems opts) ⤙ ()
  reviews ← source io visible pollSeconds (reviewRequests =<< getToken) ⤙ ()
  discuss ← source io visible pollSeconds (discussRequests =<< getToken) ⤙ ()
  matrix ← source io visible pollSeconds (menu config opts) ⤙ ()
  returnA
    ⤙
      MkStore
        { queues =
            queueList linkMode opts
              <$> mode.latest
              <*> named.latest
              <*> mail.latest
              <*> inbox.latest
              <*> unsorted.latest
              <*> reviews.latest
              <*> discuss.latest
        , contents =
            queueContents linkMode opts
              <$> mail.newest
              <*> inbox.newest
              <*> unsorted.newest
              <*> reviews.newest
              <*> discuss.newest
        , menu = matrix.latest
        , reload =
            sequence_
              [mode.reload, named.reload, mail.reload, inbox.reload, unsorted.reload, reviews.reload, discuss.reload, matrix.reload]
        }

-- | The names of the queues a Habitica daily names right now.
namedQueues ∷ MatrixConfig → IO [Text]
namedQueues config = do
  now ← getZonedTime
  habitica ← habiticaOptions =<< habiticaUserId
  mapMaybe habiticaQueue <$> habiticaDailyItems config (zonedTimeZone now) (zonedTimeToLocalTime now) habitica

-- | The data while the work mode is the given one or above it, empty below it; loading while the
--   work mode is.
fromWorkMode ∷ Monoid a ⇒ WorkMode → Loaded WorkMode → Loaded a → Loaded a
fromWorkMode from mode loaded =
  mode >>= \case
    Left err → Just (Left err)
    Right current | from <= current → loaded
    Right _ → Just (Right mempty)

-- | The work mode the work queues are shown in when every queue is worked through completely:
--   Working, so that every work queue shows completely, unless the work mode is Holiday.
completeMode ∷ WorkMode → WorkMode
completeMode = \case
  Holiday → Holiday
  _ → Working

-- | In which scope a queue is listed. Whether a work mode shows its items is up to the queue.
data Shown
  = -- | In every scope.
    Always
  | -- | In 'Urgent' only while a Habitica daily names it, in 'Full' always.
    WhenNamed
  | -- | Like 'WhenNamed', but in 'Full' too while the work mode is Holiday.
    WorkWhenNamed

-- | The queue as listed in the scope, or 'Nothing' if it is not listed. While the dailies are
--   loading, a queue that needs one is listed without items; when Habitica cannot be read,
--   every queue counts as named.
shownQueue ∷ Scope → Loaded WorkMode → Loaded [Text] → Shown → Queue → Maybe Queue
shownQueue scope mode named shown queue
  | not needsDaily = Just queue
  | otherwise = case named of
      Nothing → Just queue{items = Nothing}
      Just (Left _) → Just queue
      Just (Right names) → queue <$ guard (queue.name `elem` names)
 where
  needsDaily = case shown of
    Always → False
    WhenNamed → scope == Urgent
    WorkWhenNamed → scope == Urgent || mode == Just (Right Holiday)

-- | All queues of the scope in processing order, each listed as its 'Shown' says: the unread
--   and then the read pass of every mail queue, the Vikunja inbox, the unsortiert Vikunja tasks,
--   the GitHub review requests and the GitHub issues assigned for discussion. The mail queues
--   and the issues for discussion hold what the work mode shows, in 'Full' that of
--   'completeMode'; the issues for discussion only from work mode Working.
queueList
  ∷ Links
  → Options
  → Loaded WorkMode
  → Loaded [Text]
  → Loaded (Map FilePath (Either Text [Thread]))
  → Loaded (Seq Item)
  → Loaded (Seq Item)
  → Loaded [Issue]
  → Loaded [Issue]
  → Scope
  → [Queue]
queueList linkMode opts haMode named mail inbox unsorted reviews discuss scope =
  mapMaybe (uncurry (shownQueue scope haMode named)) $
    [(Always, mailPass Unread queue) | queue ← mailQueues]
      <> [(WhenNamed, mailPass Read queue) | queue ← mailQueues]
      <> [ (WhenNamed, MkQueue{name = "Inbox", unread = False, items = inbox})
         , (WhenNamed, MkQueue{name = "Sortieren", unread = False, items = unsorted})
         , (WorkWhenNamed, reviewQueue linkMode refs (mode *> mail *> reviews))
         , (Always, discussQueue linkMode refs (fromWorkMode Working mode (mail *> discuss)))
         ]
 where
  mode = case scope of
    Urgent → haMode
    Full → fmap completeMode <$> haMode
  mailPass selection = mailQueue opts linkMode mode selection mail
  refs = fold (mailRefs <$> (mode >>= rightToMaybe) <*> pure mailQueues <*> (mail >>= rightToMaybe))

-- | Every queue with all it would hold in any work mode, whether a Habitica daily names it or
--   not, and keeping the issues a mail is about: what must be gone before a daily naming the queue
--   counts as done.
queueContents
  ∷ Links
  → Options
  → Loaded (Map FilePath (Either Text [Thread]))
  → Loaded (Seq Item)
  → Loaded (Seq Item)
  → Loaded [Issue]
  → Loaded [Issue]
  → [Queue]
queueContents linkMode opts mail inbox unsorted reviews discuss =
  [ mailQueue opts linkMode (Just (Right mode)) selection mail queue
  | mode ← universe
  , selection ← [Unread, Read]
  , queue ← mailQueues
  ]
    <> [ MkQueue{name = "Inbox", unread = False, items = inbox}
       , MkQueue{name = "Sortieren", unread = False, items = unsorted}
       , reviewQueue linkMode [] reviews
       , discussQueue linkMode [] discuss
       ]
