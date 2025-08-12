module StatusScript.Modules.Vikunja (tasks, taskChar) where

import Data.List qualified as List
import Data.Sequence qualified as Seq
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Network.Wreq (Options, param)
import Optics
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import StatusScript.CommandUtil
import StatusScript.Env
import StatusScript.Mode
import StatusScript.Modules.GitHub (GraphQLIssue (..), IssueStatus (..), mkGraphQLIssueWarning)
import StatusScript.ReflexUtil
import StatusScript.Warnings
import Vikunja

todayBucket, doingBucket :: Int
todayBucket = 49
doingBucket = 50

bucketOpts :: Int -> Options -> Options
bucketOpts bucket = (set (lensVL (param "filter")) ["bucket_id=" <> show bucket])

getTasks :: Mode -> [GraphQLIssue] -> IO (Seq Warning)
getTasks mode issues = do
  opts <- defaultOptions
  let
    -- Partition GitHub issues by status
    (todoIssues, inProgressIssues) = List.partition (\issue -> issue.status == ToDo) issues
    todoWarnings = Seq.fromList $ fmap mkGraphQLIssueWarning todoIssues
    inProgressWarnings = Seq.fromList $ fmap mkGraphQLIssueWarning inProgressIssues

    sortmode =
      on_mode (\case Sort -> True; _ -> False) $
        (taskWarnings "Inbox" inboxChar Count <$> fetchAll (MkQuery opts [i|#{url}/projects/-2/tasks|] False))
          <> (taskWarnings "Unsortiert" unsortedChar Count <$> fetchAll (MkQuery opts [i|#{url}/projects/-3/tasks|] False))
    nextup =
      on_mode (== Normal) $
        (nothingThere <|) . (<> todoWarnings) . taskWarnings "Heute" taskChar None
          <$> fetchAll
            (MkQuery (bucketOpts todayBucket opts) [i|#{url}/projects/#{defaultProject}/views/#{defaultKanban}/tasks|] False)
    checklist =
      on_mode (/= DND) $
        taskWarnings "Checklisten" checklistChar Text <$> fetchAll (MkQuery opts [i|#{url}/projects/-4/tasks|] False)
    running =
      (inProgressWarnings <>) . taskWarnings "In Bearbeitung" activeChar Text
        <$> fetchAll
          (MkQuery (bucketOpts doingBucket opts) [i|#{url}/projects/#{defaultProject}/views/#{defaultKanban}/tasks|] False)
  retryIndefinite 60 $
    fold
      [ sortmode
      , fallback running $ fallback checklist nextup
      ]
 where
  on_mode f x = if f mode then x else pure mempty
  fallback x y = do
    a <- x
    if null a then y else pure a

checklistChar, taskChar, unsortedChar, inboxChar, missingChar, activeChar :: Char
checklistChar = toEnum 0xf10d5 -- nf-md-clipboard_list_outline
taskChar = toEnum 0xe640 -- nf-seti-checkbox_unchecked
inboxChar = toEnum 0xf1272 -- nf-md-inbox_full
unsortedChar = toEnum 0xebba -- nf-cod-type_hierarchy_sub
missingChar = toEnum 0xf12ed -- nf-md-checkbox_blank_off_outline
activeChar = toEnum 0xf070e -- nf-md-run

taskWarnings :: Text -> Char -> BarDisplay -> Seq (a, Task) -> Seq Warning
taskWarnings t c d = fmap (taskWarning t c d . snd) . Seq.sortOn (view (_2 % #position))

taskWarning :: Text -> Char -> BarDisplay -> Task -> Warning
taskWarning heading group' barDisplay t =
  MkWarning
    { description =
        if barDisplay == Text
          then case subtasks of
            [] -> [t.title]
            s : _ -> [s <> " (" <> t.title <> ")"]
          else t.title : (truncateSubTask <$> parseChecklist t.description)
    , heading
    , barDisplay
    , group = group'
    , subgroup = Nothing
    }
 where
  subtasks = parseChecklist t.description

nothingThere :: Warning
nothingThere =
  MkWarning
    { description = ["Kein Task aktiv"]
    , heading = "In Bearbeitung"
    , barDisplay = Text
    , group = missingChar
    , subgroup = Nothing
    }

truncateSubTask :: Text -> Text
truncateSubTask t = [i|#{taskChar}  #{Text.take 30 t}#{if Text.length t > 30 then "…" else ""}|]

parseChecklist :: Text -> [Text]
parseChecklist =
  fmap (fst . Text.breakOn "</p>" . Text.drop 3 . snd . Text.breakOn "<p>")
    . drop 1
    . Text.splitOn "<li data-checked=\"false\""

tasks :: MonadHeadlessApp t m => Env -> Dynamic t Mode -> Dynamic t [GraphQLIssue] -> m (Dynamic t [Warning])
tasks env mode issues = do
  tick <- taggedAndUpdated mode <$> tickEvent 60
  let combinedDyn = (,) <$> mode <*> issues
  ev <- performEventThreaded env (tagPromptlyDyn combinedDyn tick) (uncurry getTasks)
  holdDyn mempty (toList <$> ev)
