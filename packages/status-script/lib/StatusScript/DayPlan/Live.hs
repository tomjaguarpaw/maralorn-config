module StatusScript.DayPlan.Live
  ( ChecklistRef (..)
  , OpenItem (..)
  , Agenda (..)
  , openItems
  , currentAgenda
  , renderProblem
  )
where

import Control.Exception.Safe (throwIO, tryAny)
import Data.Aeson qualified as Aeson
import Data.List.Extra (nubOrdOn)
import Data.String.Interpolate (i)
import Data.Time (LocalTime (..), ZonedTime (..), getZonedTime)
import GHC.Generics (Generically (..))
import Network.Wreq (param)
import Optics hiding (Empty, view)
import Relude
import Say (sayErr)
import StatusScript.DayPlan
import StatusScript.DayPlan.Files
import StatusScript.DayPlan.Syntax (entryRef)
import StatusScript.Modules.GitHub (FoundIssue (..), getToken, openIssueTitle, searchIssues)
import StatusScript.Modules.Habitica
  ( ChecklistItem (..)
  , Daily (..)
  , Tag (..)
  , Todo (..)
  , fetchDailies
  , fetchTags
  , fetchTodos
  , habiticaOptions
  )
import StatusScript.Modules.Vikunja (taskChar)
import System.FilePath (takeFileName)
import Vikunja qualified

-- | A Habitica daily's checklist entry, as needed to tick it.
data ChecklistRef = MkChecklistRef {task ∷ Text, item ∷ Text, text ∷ Text}
  deriving stock (Eq, Show, Generic)
  deriving Aeson.ToJSON via (Generically ChecklistRef)

data OpenItem = MkOpenItem
  { key ∷ Text
  -- ^ 'singleKey' form; checklist entries are @habitica:\<daily\>\/\<entry\>@.
  , title ∷ Text
  -- ^ Checklist entries read @\<daily\>: \<entry\>@.
  , icon ∷ Char
  , checklist ∷ Maybe ChecklistRef
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.ToJSON via (Generically OpenItem)

-- | "What now" (at most one element, eww cannot index null), "what next", and file problems.
data Agenda = MkAgenda {now ∷ [OpenItem], next ∷ [OpenItem], problems ∷ [Text]}
  deriving stock (Eq, Show, Generic)
  deriving Aeson.ToJSON via (Generically Agenda)

githubIcon, habiticaIcon ∷ Char
githubIcon = toEnum 0xf09b -- nf-fa-github
habiticaIcon = toEnum 0xf04e5 -- nf-md-sword

-- | Expanded in order, done items dropped, de-duplicated by key at the first position.
-- An entry that fails to expand is dropped and reported as a problem line.
openItems ∷ Config → [Entry] → IO ([OpenItem], [Text])
openItems config entries = do
  today ← localDay . zonedTimeToLocalTime <$> getZonedTime
  vikunja ← Vikunja.defaultOptions
  github ← getToken
  habitica ← habiticaOptions config.habiticaUserId
  todosOrFail ← lazily (any isTodo entries) (fetchTodos habitica)
  tagsOrFail ← lazily (any isTag entries) (fetchTags habitica)
  dailiesOrFail ← lazily (any isTag entries) (fetchDailies habitica today)
  let expand = \case
        Single (VikunjaTask n) →
          Vikunja.fetchTask vikunja n <&> \case
            Just (_, task) | not task.done → [vikunjaItem task]
            _ → []
        Single (HabiticaTodo todoId) → do
          todos ← todosOrFail
          pure [habiticaItem todo | todo ← todos, todo.id == todoId]
        Single (GitHubIssue ref) →
          openIssueTitle github ref <&> foldMap \title → [issueItem ref title]
        Live (VikunjaBucket MkBucketRef{project, view, bucket}) →
          Vikunja.fetchAll
            Vikunja.MkQuery
              { opts = vikunja & lensVL (param "filter") .~ [[i|bucket_id=#{bucket}|]]
              , path = [i|#{Vikunja.url}/projects/#{project}/views/#{view}/tasks|]
              , inBuckets = False
              }
            <&> \found → vikunjaItem <$> sortOn (.position) (filter (not . (.done)) (snd <$> toList found))
        Live (HabiticaTag name) → do
          tags ← tagsOrFail
          dailies ← dailiesOrFail
          case [tag.id | tag ← tags, tag.name == name] of
            [] → do
              sayErr [i|Unknown Habitica tag #{name}|]
              pure []
            tagIds →
              pure
                [ item
                | daily ← dailies
                , daily.isDue
                , not daily.completed
                , any (`elem` tagIds) (fromMaybe [] daily.tags)
                , item ← dailyItems daily
                ]
        Live (GitHubProject MkProjectRef{owner, number}) →
          searchIssues github [i|is:issue is:open assignee:@me project:#{owner}/#{number} sort:updated-desc|]
            <&> \issues →
              [ issueItem issue.ref issue.title
              | issue ← issues
              , any (\(project, status) → project == number && status `elem` ["ToDo", "In Progress"]) issue.statuses
              ]
      expandEntry entry =
        tryAny (expand entry) <&> \case
          Right found → (found, [])
          Left err → ([], [entryRef entry <> ": " <> toText (displayException err)])
  results ← traverse expandEntry entries
  pure (nubOrdOn (.key) (concatMap fst results), concatMap snd results)
 where
  lazily needed act = do
    fetched ← if needed then tryAny act else pure (Right [])
    pure (either throwIO pure fetched)
  isTodo = \case Single (HabiticaTodo _) → True; _ → False
  isTag = \case Live (HabiticaTag _) → True; _ → False

vikunjaItem ∷ Vikunja.Task → OpenItem
vikunjaItem task = MkOpenItem{key = singleKey (VikunjaTask task.id), title = task.title, icon = taskChar, checklist = Nothing}

habiticaItem ∷ Todo → OpenItem
habiticaItem todo = MkOpenItem{key = singleKey (HabiticaTodo todo.id), title = todo.text, icon = habiticaIcon, checklist = Nothing}

issueItem ∷ IssueRef → Text → OpenItem
issueItem ref@MkIssueRef{owner, repo, number} title =
  MkOpenItem
    { key = singleKey (GitHubIssue ref)
    , title = [i|#{owner}/#{repo}\##{number}: #{title}|]
    , icon = githubIcon
    , checklist = Nothing
    }

dailyItems ∷ Daily → [OpenItem]
dailyItems daily = case fromMaybe [] daily.checklist of
  [] → [MkOpenItem{key = singleKey (HabiticaTodo daily.id), title = daily.text, icon = habiticaIcon, checklist = Nothing}]
  entries →
    [ MkOpenItem
        { key = singleKey (HabiticaTodo daily.id) <> "/" <> entry.id
        , title = daily.text <> ": " <> entry.text
        , icon = habiticaIcon
        , checklist = Just MkChecklistRef{task = daily.id, item = entry.id, text = entry.text}
        }
    | entry ← entries
    , not entry.completed
    ]

-- | Today's agenda at the current local time, read from the folder.
currentAgenda ∷ Config → IO Agenda
currentAgenda config = do
  LocalTime{localDay = today, localTimeOfDay} ← zonedTimeToLocalTime <$> getZonedTime
  (templates, templateProblems) ← readTemplates config
  (_, plan, dayProblems) ← readDay config today
  let (template, chosenProblems) = dayTemplate (dayPath config today) templates today plan
  (items, itemProblems) ← openItems config (orderedEntries template plan localTimeOfDay)
  pure
    MkAgenda
      { now = take 1 items
      , next = drop 1 items
      , problems = (renderProblem <$> templateProblems <> dayProblems <> chosenProblems) <> itemProblems
      }

renderProblem ∷ Problem → Text
renderProblem MkProblem{file, line, message} =
  toText (takeFileName file) <> case line of
    Just n → ":" <> show n <> ": " <> message
    Nothing → ": " <> message
