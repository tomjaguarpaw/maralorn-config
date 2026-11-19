module StatusScript.Matrix
  ( MatrixConfig (..)
  , ContextConfig (..)
  , GitHubProject (..)
  , readMatrixConfig
  , Horizon (..)
  , Source (..)
  , ChecklistRef (..)
  , Finish (..)
  , MatrixItem (..)
  , MatrixOptions (..)
  , dueHorizon
  , fetchMatrix
  , habiticaDailyItems
  , habiticaQueue
  , nowAndNext
  , vikunjaContext
  , queueContext
  , fetchVisible
  , setContext
  , taskChar
  , parseChecklist
  , truncateSubTask
  )
where

import Control.Concurrent.Async (forConcurrently)
import Control.Exception.Safe (throwIO, throwString, tryAny)
import Control.Monad.Extra (concatMapM)
import Data.Aeson (Value, eitherDecode', withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.List (findIndex, lookup)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time
  ( Day
  , LocalTime (..)
  , TimeOfDay (..)
  , TimeZone
  , UTCTime
  , ZonedTime (..)
  , addDays
  , dayOfWeek
  , defaultTimeLocale
  , getZonedTime
  , localTimeToUTC
  , parseTimeM
  , utcToLocalTime
  , zonedTimeToUTC
  )
import GHC.Generics (Generically (..))
import GitHub (Auth)
import Network.Wreq qualified as Wreq
import Optics
import Relude
import Say (sayErr)
import StatusScript.Mode (WorkMode (..), wreqOptions)
import StatusScript.Modules.GitHub (FoundIssue (..), IssueRef (..), searchIssues)
import StatusScript.Modules.Habitica
  ( ChecklistItem (..)
  , Daily (..)
  , Tag (..)
  , Todo (..)
  , fetchDailies
  , fetchDayStart
  , fetchTags
  , fetchTodos
  )
import System.Directory qualified as Directory
import System.Timeout (timeout)
import Vikunja qualified

-- | Contents of @task-matrix.json@.
newtype MatrixConfig = MkMatrixConfig {contexts ∷ [ContextConfig]}
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically MatrixConfig)

-- | A context and what goes into it. Earlier contexts win where an item matches several.
data ContextConfig = MkContextConfig
  { key ∷ Text
  -- ^ Names the Home Assistant switch @input_boolean.kontext_\<key\>@, unless 'followsWorkMode'.
  , name ∷ Text
  -- ^ Shown to the user.
  , followsWorkMode ∷ Bool
  -- ^ Visible exactly when the work mode is 'Working'; it has no switch.
  , fallback ∷ Bool
  -- ^ Takes the items no other context claims, except Habitica dailies; the first such entry wins.
  , vikunjaLabel ∷ Maybe Int
  -- ^ Only for Vikunja's own filters; never read to find a context.
  , vikunjaRoots ∷ [Int]
  -- ^ Task ids whose tree (themselves and everything below) belongs here.
  , habiticaTags ∷ [Text]
  -- ^ Habitica tag names; a daily shows up only in a context that lists one of its tags.
  , habiticaTodos ∷ Bool
  , githubProjects ∷ [GitHubProject]
  , inboxQueues ∷ [Text]
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically ContextConfig)

data GitHubProject = MkGitHubProject {owner ∷ Text, number ∷ Int}
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically GitHubProject)

-- | Reads @task-matrix.json@ from the XDG config directory; no contexts if it is absent.
readMatrixConfig ∷ IO MatrixConfig
readMatrixConfig = do
  path ← Directory.getXdgDirectory Directory.XdgConfig "task-matrix.json"
  exists ← Directory.doesFileExist path
  if exists
    then
      Aeson.eitherDecodeFileStrict path >>= \case
        Left err → throwString [i|Cannot decode #{path}: #{err}|]
        Right config → pure config
    else do
      sayErr [i|No #{path}, the task matrix is empty.|]
      pure (MkMatrixConfig [])

-- | How soon an item is meant to be done; later constructors are more urgent.
data Horizon = Inbox | Backlog | NextWeek | ThisWeek | Tomorrow | Today | Doing
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Where an item comes from; the constructor order is the order within a cell.
data Source
  = -- | A Habitica daily; 'nowAndNext' ranks it right after Doing.
    FromHabiticaDaily
  | -- | A Habitica todo.
    FromHabitica
  | FromVikunja
  | FromGitHub
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | A Habitica daily's checklist entry, as needed to tick it.
data ChecklistRef = MkChecklistRef {task ∷ Text, item ∷ Text, text ∷ Text}
  deriving stock (Eq, Show)

-- | How the item is marked done from the inbox menu.
data Finish
  = VikunjaDone Int
  | -- | Score up a Habitica todo or a daily without checklist, by task id.
    HabiticaScore Text
  | HabiticaTick ChecklistRef
  deriving stock (Eq, Show)

data MatrixItem = MkMatrixItem
  { horizon ∷ Horizon
  , context ∷ Int
  -- ^ Index of its context in 'MatrixConfig.contexts'.
  , source ∷ Source
  , title ∷ Text
  , icon ∷ Char
  , subtasks ∷ [Text]
  -- ^ Open checklist entries of a Vikunja task, for the overlay and the topbar.
  , finish ∷ Maybe Finish
  -- ^ 'Nothing' for GitHub issues.
  }
  deriving stock (Eq, Show)

-- | Credentials of every source.
data MatrixOptions = MkMatrixOptions {vikunja ∷ Wreq.Options, habitica ∷ Wreq.Options, github ∷ Auth}

-- | Horizon of a due date seen on the given day: today or overdue Today, until the coming Sunday
--   (on a Sunday that day) ThisWeek, later Backlog.
dueHorizon ∷ Day → Day → Horizon
dueHorizon today due
  | due <= today = Today
  | due <= addDays (toInteger (7 - fromEnum (dayOfWeek today))) today = ThisWeek
  | otherwise = Backlog

fallbackIndex ∷ MatrixConfig → Maybe Int
fallbackIndex config = findIndex (.fallback) config.contexts

-- | The context index of a Vikunja task among the open board tasks: 'Vikunja.treeContext' over the
--   contexts' roots, else the fallback. Labels are not read.
vikunjaContext ∷ MatrixConfig → Map Int Vikunja.Task → Vikunja.Task → Maybe Int
vikunjaContext config board task =
  Vikunja.treeContext ((.vikunjaRoots) <$> config.contexts) board task <|> fallbackIndex config

-- | The context index of an inbox queue: the first context listing it, else the fallback.
queueContext ∷ MatrixConfig → Text → Maybe Int
queueContext config queue =
  findIndex (elem queue . (.inboxQueues)) config.contexts <|> fallbackIndex config

-- | Doing, then due Habitica dailies, then the rest of Today, of the visible contexts: each by
--   horizon, then context order, then 'Source', then the source's own order (stable sort).
nowAndNext ∷ MatrixConfig → Set Text → [MatrixItem] → [MatrixItem]
nowAndNext config visible =
  sortOn (\item → (item.horizon /= Doing, item.source /= FromHabiticaDaily, Down item.horizon, item.context, item.source)) . filter \item →
    item.horizon >= Today && maybe False ((`Set.member` visible) . (.key)) (config.contexts !!? item.context)

-- | Every item that a context claims, each source in its own order, and fetch problems as text;
--   a failing source drops out and adds a problem.
fetchMatrix ∷ MatrixConfig → MatrixOptions → IO ([MatrixItem], [Text])
fetchMatrix config options = do
  now ← getZonedTime
  let localNow = zonedTimeToLocalTime now
      today = localDay localNow
      zone = zonedTimeZone now
  results ←
    sequence
      [ orProblem "Vikunja" (vikunjaItems config zone today options.vikunja)
      , orProblem "Habitica" (habiticaItems config zone localNow options.habitica)
      , orProblem "GitHub" (githubItems config today options.github)
      ]
  pure (concatMap fst results, concatMap snd results)
 where
  orProblem name action =
    tryAny action <&> \case
      Right found → (found, [])
      Left err → ([], [name <> ": " <> toText (displayException err)])

localDayIn ∷ TimeZone → UTCTime → Day
localDayIn zone = localDay . utcToLocalTime zone

vikunjaItems ∷ MatrixConfig → TimeZone → Day → Wreq.Options → IO [MatrixItem]
vikunjaItems config zone today opts = do
  board ← toList <$> Vikunja.fetchBoard opts
  let byId = Map.fromList [(task.id, task) | task ← board]
  pure
    [ MkMatrixItem
        { horizon = maybe column (max column . dueHorizon today . localDayIn zone . zonedTimeToUTC) due
        , context
        , source = FromVikunja
        , title = task.title
        , icon = taskChar
        , subtasks
        , finish = Just (VikunjaDone task.id)
        }
    | task ← sortOn (.position) board
    , let due = preview (#_Time % _Just) task.due_date
    , let subtasks = truncateSubTask <$> parseChecklist task.description
    , Just column ← [lookup task.bucket_id columns]
    , Just context ← [vikunjaContext config byId task]
    ]
 where
  columns =
    [ (Vikunja.inboxBucket, Inbox)
    , (Vikunja.backlogBucket, Backlog)
    , (Vikunja.nextWeekBucket, NextWeek)
    , (Vikunja.weekBucket, ThisWeek)
    , (Vikunja.tomorrowBucket, Tomorrow)
    , (Vikunja.todayBucket, Today)
    , (Vikunja.doingBucket, Doing)
    ]

habiticaIcon ∷ Char
habiticaIcon = toEnum 0xf04e5 -- nf-md-sword

habiticaItems ∷ MatrixConfig → TimeZone → LocalTime → Wreq.Options → IO [MatrixItem]
habiticaItems config zone now opts = do
  todos ← fetchTodos opts
  dailies ← habiticaDailyItems config zone now opts
  let todoContext = findIndex (.habiticaTodos) config.contexts <|> fallbackIndex config
  pure $
    [ habiticaItem
        FromHabitica
        (maybe Backlog (dueHorizon (localDay now) . localDayIn zone) todo.date)
        context
        todo.text
        (HabiticaScore todo.id)
    | todo ← todos
    , Just context ← [todoContext]
    ]
      <> dailies

-- | The Today items of the Habitica dailies that are due, not completed and past the time their
--   title names, each in the first context listing one of its tags: one per open checklist entry,
--   or the daily itself without a checklist.
habiticaDailyItems ∷ MatrixConfig → TimeZone → LocalTime → Wreq.Options → IO [MatrixItem]
habiticaDailyItems config zone now opts = do
  tags ← fetchTags opts
  dailies ← fetchDailies opts (localTimeToUTC zone now)
  dayStart ← fetchDayStart opts
  let dailyContext daily = findIndex (any (`elem` tagNames daily) . (.habiticaTags)) config.contexts
      tagNames daily = [tag.name | tag ← tags, tag.id `elem` fromMaybe [] daily.tags]
  pure
    [ item
    | daily ← dailies
    , daily.isDue
    , not daily.completed
    , all (\time → sinceDayStart dayStart time <= sinceDayStart dayStart (localTimeOfDay now)) (dailyTime daily.text)
    , Just context ← [dailyContext daily]
    , item ← dailyItems context daily
    ]

habiticaItem ∷ Source → Horizon → Int → Text → Finish → MatrixItem
habiticaItem source horizon context title finish =
  MkMatrixItem{horizon, context, source, title, icon = habiticaIcon, subtasks = [], finish = Just finish}

-- | The time of day a daily's title names as @(H:MM)@, e.g. @Aufstehen (8:30)@; the first one wins.
dailyTime ∷ Text → Maybe TimeOfDay
dailyTime =
  listToMaybe
    . mapMaybe (parseTimeM False defaultTimeLocale "%-H:%M" . toString . fst . Text.breakOn ")")
    . drop 1
    . Text.splitOn "("

-- | Minutes from the given day start hour to the time of day, wrapping past midnight.
sinceDayStart ∷ Int → TimeOfDay → Int
sinceDayStart dayStart time = (time.todHour * 60 + time.todMin - dayStart * 60) `mod` (24 * 60)

-- | A daily's title without the time 'dailyTime' reads from it.
withoutTime ∷ Text → Text
withoutTime title =
  fromMaybe title $
    listToMaybe
      [ Text.strip (Text.stripEnd before <> " " <> Text.stripStart (Text.drop 1 after))
      | (before, rest) ← Text.breakOnAll "(" title
      , let (inside, after) = Text.breakOn ")" (Text.drop 1 rest)
      , isJust (parseTimeM @_ @TimeOfDay False defaultTimeLocale "%-H:%M" (toString inside))
      ]

dailyItems ∷ Int → Daily → [MatrixItem]
dailyItems context daily = case fromMaybe [] daily.checklist of
  [] → [habiticaItem FromHabiticaDaily Today context (withoutTime daily.text) (HabiticaScore daily.id)]
  entries →
    [ habiticaItem
        FromHabiticaDaily
        Today
        context
        (withoutTime daily.text <> ": " <> Text.stripEnd (Text.dropWhileEnd (== '*') entry.text))
        (HabiticaTick MkChecklistRef{task = daily.id, item = entry.id, text = entry.text})
    | entry ← entries
    , not entry.completed
    ]

-- | The inbox queue a Habitica daily item is named after: an open checklist entry by its text,
--   a daily without checklist by its title.
habiticaQueue ∷ MatrixItem → Maybe Text
habiticaQueue item = case item.finish of
  Just (HabiticaTick checklist) → Just checklist.text
  Just (HabiticaScore _) | item.source == FromHabiticaDaily → Just item.title
  _ → Nothing

taskChar ∷ Char
taskChar = toEnum 0xe640 -- nf-seti-checkbox_unchecked

truncateSubTask ∷ Text → Text
truncateSubTask t = [i|#{Text.take 30 t}#{if Text.length t > 30 then "…" else ""}|]

-- | The unchecked entries of the checklist in a Vikunja task description.
parseChecklist ∷ Text → [Text]
parseChecklist =
  fmap (fst . Text.breakOn "</p>" . Text.drop 3 . snd . Text.breakOn "<p>")
    . drop 1
    . Text.splitOn "<li data-checked=\"false\""

githubIcon ∷ Char
githubIcon = toEnum 0xf09b -- nf-fa-github

githubItems ∷ MatrixConfig → Day → Auth → IO [MatrixItem]
githubItems config today auth =
  flip concatMapM (zip [0 ..] config.contexts) \(context, contextConfig) →
    flip concatMapM contextConfig.githubProjects \MkGitHubProject{owner, number} → do
      found ← searchIssues auth [i|is:issue is:open assignee:@me project:#{owner}/#{number} sort:updated-desc|]
      pure
        [ MkMatrixItem
            { horizon
            , context
            , source = FromGitHub
            , title = [i|#{owner'}/#{repo}\##{issueNumber}: #{issueTitle}|]
            , icon = githubIcon
            , subtasks = []
            , finish = Nothing
            }
        | issue ← found
        , let MkIssueRef{owner = owner', repo, number = issueNumber} = issue.ref
        , let issueTitle = issue.title
        , Just horizon ← [issueHorizon today number issue]
        ]

issueHorizon ∷ Day → Int → FoundIssue → Maybe Horizon
issueHorizon today project issue
  | status == Just "Review" = Nothing
  | status == Just "In Progress" = Just Doing
  | any current issue.iterations = Just ThisWeek
  | status == Just "ToDo" = Just Backlog
  | otherwise = Nothing
 where
  status = lookup project issue.statuses
  current (number, start, duration) = number == project && start <= today && today < addDays duration start

entityId ∷ ContextConfig → Text
entityId context = "input_boolean.kontext_" <> context.key

-- | The keys of the visible contexts. A context that follows the work mode is visible while
--   working. For the others, a switch that is missing, unreachable, unparsable or takes longer
--   than two seconds counts as on.
fetchVisible ∷ MatrixConfig → WorkMode → IO (Set Text)
fetchVisible config workMode = do
  opts ← tryAny wreqOptions
  states ← forConcurrently config.contexts \context →
    if context.followsWorkMode
      then pure (context.key, workMode == Working)
      else do
        switch ← timeout 2_000_000 (tryAny (either throwIO (`switchState` context) opts))
        pure (context.key, maybe True (either (const True) (/= "off")) switch)
  pure (Set.fromList [key | (key, True) ← states])

switchState ∷ Wreq.Options → ContextConfig → IO Text
switchState opts context = do
  response ← Wreq.getWith opts [i|https://home.maralorn.de/api/states/#{entityId context}|]
  either (throwString . ("Cannot parse switch state: " <>)) pure $
    eitherDecode' (response ^. lensVL Wreq.responseBody) >>= parseEither parseState
 where
  parseState ∷ Value → Parser Text
  parseState = withObject "state" (.: "state")

-- | Turn one context's switch on or off.
setContext ∷ ContextConfig → Bool → IO ()
setContext context on = do
  opts ← wreqOptions
  void $
    Wreq.postWith
      opts
      [i|https://home.maralorn.de/api/services/input_boolean/turn_#{if on then "on" else "off" ∷ Text}|]
      (Aeson.object ["entity_id" .= entityId context])
