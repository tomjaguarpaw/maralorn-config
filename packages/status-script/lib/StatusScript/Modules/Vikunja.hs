module StatusScript.Modules.Vikunja (tasks, taskChar) where

import Data.List qualified as List
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time (getZonedTime, zonedTimeToLocalTime)
import Network.Wreq (Options, param)
import Optics hiding (Empty)
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import StatusScript.CommandUtil
import StatusScript.DayPlan.Files (readConfig, scheduled)
import StatusScript.DayPlan.Syntax (Single (..))
import StatusScript.Env
import StatusScript.Mode
import StatusScript.Modules.GitHub (GraphQLIssue (..), IssueStatus (..), mkGraphQLIssueWarning)
import StatusScript.ReflexUtil
import StatusScript.Warnings
import Vikunja

todayBucket, doingBucket, checklistBucket, checklistProject, checklistView ∷ Int
todayBucket = 49
doingBucket = 50
checklistBucket = 57
checklistProject = 40
checklistView = 132

bucketOpts ∷ Int → Options → Options
bucketOpts bucket = (set (lensVL (param "filter")) ["bucket_id=" <> show bucket])

data Level = Active | Upcoming | Listing

-- | Drops the tasks that a day plan still schedules; without a day-plan config nothing is dropped.
unscheduled ∷ IO (Seq (a, Task)) → IO (Seq (a, Task))
unscheduled fetch = do
  found ← fetch
  readConfig >>= \case
    Nothing → pure found
    Just config → do
      now ← zonedTimeToLocalTime <$> getZonedTime
      planned ← scheduled config now
      pure $ Seq.filter (\(_, t) → not (Set.member (VikunjaTask t.id) planned)) found

getTasks ∷ Modes → [GraphQLIssue] → IO (Seq Warning)
getTasks (mode, work_mode) issues = do
  opts ← defaultOptions
  let
    -- Partition GitHub issues by status
    (todoIssues, inProgressIssues) = List.partition (\issue → issue.status == ToDo) issues
    todoWarnings = Seq.fromList $ fmap mkGraphQLIssueWarning todoIssues
    inProgressWarnings = Seq.fromList $ fmap mkGraphQLIssueWarning inProgressIssues

    sortmode =
      on_mode (\case Sort → True; _ → False) $
        (taskWarnings "Inbox" inboxChar Listing <$> unscheduled (fetchAll (MkQuery opts [i|#{url}/projects/-2/tasks|] False)))
          <> ( taskWarnings "Unsortiert" unsortedChar Listing
                 <$> unscheduled (fetchAll (MkQuery opts [i|#{url}/projects/-3/tasks|] False))
             )
    nextup =
      on_mode (== Normal) $
        (nothingThere <|) . (if work_mode == Working then (todoWarnings <>) else id) . taskWarnings "Heute" taskChar Upcoming
          <$> fetchAll
            (MkQuery (bucketOpts todayBucket opts) [i|#{url}/projects/#{defaultProject}/views/#{defaultKanban}/tasks|] False)
    checklist =
      on_mode (/= DND) $
        taskWarnings "Checklisten" checklistChar Active
          <$> fetchAll
            ( MkQuery
                ((over (lensVL (param "filter")) (fmap ("start_date<=now-2h && " <>))) $ bucketOpts checklistBucket opts)
                [i|#{url}/projects/#{checklistProject}/views/#{checklistView}/tasks|]
                False
            )
    running =
      taskWarnings "In Bearbeitung" activeChar Active
        <$> fetchAll
          (MkQuery (bucketOpts doingBucket opts) [i|#{url}/projects/#{defaultProject}/views/#{defaultKanban}/tasks|] False)
  retryIndefinite 60 $
    fold
      [ sortmode
      , fallback
          ( ( if work_mode == Working
                then (only_first_bar inProgressWarnings <>) . only_first_bar
                else only_first_bar . (<> inProgressWarnings)
            )
              <$> (running <> checklist)
          )
          nextup
      ]
 where
  on_mode f x = if f mode then x else pure mempty
  only_first_bar ∷ Traversable f ⇒ f Warning → f Warning
  only_first_bar =
    flip evalState False . traverse \x → do
      found ← get
      put $ found || has #_Text x.barDisplay
      pure $ x & if found then #barDisplay .~ None else id
  fallback x y = do
    a ← x
    if null a then y else pure a

checklistChar, taskChar, unsortedChar, inboxChar, missingChar, activeChar ∷ Char
checklistChar = toEnum 0xf10d5 -- nf-md-clipboard_list_outline
taskChar = toEnum 0xe640 -- nf-seti-checkbox_unchecked
inboxChar = toEnum 0xf1272 -- nf-md-inbox_full
unsortedChar = toEnum 0xebba -- nf-cod-type_hierarchy_sub
missingChar = toEnum 0xf12ed -- nf-md-checkbox_blank_off_outline
activeChar = toEnum 0xf070e -- nf-md-run

taskWarnings ∷ Text → Char → Level → Seq (a, Task) → Seq Warning
taskWarnings t c d = fmap (taskWarning t c d . snd) . Seq.sortOn (view (_2 % #position))

taskWarning ∷ Text → Char → Level → Task → Warning
taskWarning heading group' level t =
  MkWarning
    { description = t.title : ffor subtasks (\s → [i|#{taskChar}  #{s}|])
    , heading
    , barDisplay = case level of
        Listing → Count
        Active → Text case subtasks of
          [] → t.title
          s : _ → s
        Upcoming → None
    , group = group'
    , subgroup = Nothing
    }
 where
  subtasks = truncateSubTask <$> parseChecklist t.description

nothingThere ∷ Warning
nothingThere =
  MkWarning
    { description = []
    , heading = "In Bearbeitung"
    , barDisplay = Text "Kein Task aktiv"
    , group = missingChar
    , subgroup = Nothing
    }

truncateSubTask ∷ Text → Text
truncateSubTask t = [i|#{Text.take 30 t}#{if Text.length t > 30 then "…" else ""}|]

parseChecklist ∷ Text → [Text]
parseChecklist =
  fmap (fst . Text.breakOn "</p>" . Text.drop 3 . snd . Text.breakOn "<p>")
    . drop 1
    . Text.splitOn "<li data-checked=\"false\""

tasks ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Modes → Dynamic t [GraphQLIssue] → m (Dynamic t [Warning])
tasks env mode issues = do
  tick ← taggedAndUpdated mode <$> tickEvent 60
  let combinedDyn = (,) <$> mode <*> issues
  ev ← performEventThreaded env (tagPromptlyDyn combinedDyn tick) (uncurry getTasks)
  holdDyn mempty (toList <$> ev)
