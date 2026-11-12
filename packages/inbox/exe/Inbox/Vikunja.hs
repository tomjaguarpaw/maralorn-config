-- | Vikunja tasks: the inbox filter's items, and the unsortiert filter as a queue, whose tasks get
--   placed below a parent task.
module Inbox.Vikunja (vikunjaInboxItems, vikunjaUnsorted) where

import Data.Aeson (Value)
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Sequence ((|>))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time
  ( Day
  , LocalTime (..)
  , ZonedTime (..)
  , addDays
  , getCurrentTimeZone
  , getTimeZone
  , getZonedTime
  , localTimeToUTC
  , midnight
  , zonedTimeToLocalTime
  )
import Inbox (Action (..), Item (..), Queue (..), parseDay, typstText)
import Inbox.DayPlan (planAction)
import Network.Wreq (Options)
import Relude
import StatusScript.DayPlan (Single (..))
import StatusScript.DayPlan.Files (Config, scheduled)
import System.Exit (ExitCode (..))
import System.Process.Typed (byteStringInput, readProcess, setStdin)
import System.Process.Typed qualified as Process
import Vikunja

-- | The tasks of the inbox filter.
vikunjaInboxItems ∷ Options → Maybe Config → IO (Seq Item)
vikunjaInboxItems opts cfg = fmap (taskItem opts cfg) <$> unscheduled cfg (fetchAll (MkQuery opts [i|#{url}/projects/-2/tasks|] False))

-- | The tasks of the unsortiert filter, to be placed below a parent task.
vikunjaUnsorted ∷ Options → Maybe Config → Queue
vikunjaUnsorted opts cfg =
  MkQueue
    { name = "Sortieren"
    , unread = False
    , fetch = fmap (unsortedItem opts cfg) <$> unscheduled cfg (fetchAll (MkQuery opts [i|#{url}/projects/-3/tasks|] False))
    }

-- | Drops the tasks that a day plan still schedules; without a day-plan config nothing is dropped.
unscheduled ∷ Maybe Config → IO (Seq (a, Task)) → IO (Seq (a, Task))
unscheduled cfg fetch = do
  found ← fetch
  case cfg of
    Nothing → pure found
    Just config → do
      now ← zonedTimeToLocalTime <$> getZonedTime
      planned ← scheduled config now
      pure $ Seq.filter (\(_, t) → not (Set.member (VikunjaTask t.id) planned)) found

unsortedItem ∷ Options → Maybe Config → (Value, Task) → Item
unsortedItem opts cfg (value, task) =
  MkItem
    { key = "vikunja:" <> show task.id
    , version = show task.updated
    , open = (,actions) <$> taskText task
    }
 where
  actions =
    fromList
      [
        ( "Einsortieren"
        , Load (parentTree opts task <$> fetchOpenTasks opts)
        )
      ]
      <> planActions
      <> fromList
        [ renameAction opts (value, task)
        , doneAction opts (value, task)
        , deleteAction opts (value, task)
        ]
  planActions = fromList [("In Tagesplan", planAction config Act (VikunjaTask task.id) task.title) | Just config ← [cfg]]

-- | Find the new parent of the task by walking down the task tree. The top lists the tasks without
--   an open parent that have open subtasks or are categories, and “Suchen” for any task; every
--   further step offers the task chosen above itself and its open subtasks.
parentTree ∷ Options → Task → Seq Task → Action
parentTree opts self tasks = level []
 where
  excluded = descendants self tasks
  candidates = Seq.filter (\t → t.id /= self.id && t.id `Set.notMember` excluded) tasks
  known = Set.fromList (toList ((.id) <$> candidates))
  children = Map.fromListWith (<>) [(p, one t) | t ← toList candidates, p ← openParents t, Set.member p known]
  isTop t = not (any (`Set.member` known) (openParents t)) && (Map.member t.id children || isCategory t)
  pick = Act . setParent opts self
  level path =
    Choose (question path) $
      fromList
        ( [("Eine Ebene hoch", level rest) | _ : rest ← [path]]
            <> [("Hierher", pick t) | t : _ ← [path]]
            <> [("Suchen", parentSearch opts self tasks) | null path]
        )
        <> fmap (entry path) (Seq.sortOn (.title) (maybe (Seq.filter isTop candidates) below (viaNonEmpty head path)))
  below t = Map.findWithDefault mempty t.id children
  entry path t
    | Map.member t.id children = (t.title <> " ›", level (t : path))
    | otherwise = (t.title, pick t)
  question path =
    "Unter welche Aufgabe?"
      <> if null path then "" else "\n\n" <> typstText (Text.intercalate " › " (reverse ((.title) <$> path)))

-- | Find the new parent of the task by its path in the task tree.
parentSearch ∷ Options → Task → Seq Task → Action
parentSearch opts self tasks =
  Search "Unter welche Aufgabe?" (pure (fmap (Act . setParent opts self) <$> parentChoices self tasks))

-- | The tasks labelled with their path from the top of the task tree, sorted by it.
--   Leaves out the given task and everything below it.
parentChoices ∷ Task → Seq Task → Seq (Text, Task)
parentChoices self tasks =
  Seq.sortOn fst . fromList $
    [ (Text.intercalate " › " (reverse ((.title) <$> ancestry t)), t)
    | t ← toList tasks
    , t.id /= self.id
    , t.id `Set.notMember` below
    ]
 where
  below = descendants self tasks
  byId = Map.fromList [(t.id, t) | t ← toList tasks]
  ancestry = go mempty
  go seen t
    | Set.member t.id seen = []
    | otherwise = t : maybe [] (go (Set.insert t.id seen)) ((`Map.lookup` byId) =<< viaNonEmpty head (openParents t))

taskItem ∷ Options → Maybe Config → (Value, Task) → Item
taskItem opts cfg (value, task) =
  MkItem
    { key = "vikunja:" <> show task.id
    , version = show task.updated
    , open = (,actions) <$> taskText task
    }
 where
  actions =
    fromList
      [ ("Vielleicht", Act (void (move maybeBucket)))
      , ("Abwarten", Act (void (move awaitingBucket)))
      ,
        ( "Verschieben"
        , Choose "Verschieben bis …" $
            fromList
              [ (label, Act (postponeBy opts (value, task) n))
              | (label, n) ←
                  [("Morgen", 1), ("In 3 Tagen", 3), ("Nächste Woche", 7), ("Nächster Monat", 30)]
              ]
              <> one ("Datum eingeben", Ask "Datum (JJJJ-MM-TT)" "" (fmap (Act . postponeUntil opts (value, task)) . parseDay))
        )
      , ("Einplanen", Choose "In welche Spalte?" (fmap (\b → Act (void (move b))) <$> scheduleBucketNames))
      , ("Unteraufgaben anlegen", subtasks mempty)
      ]
      <> planActions
      <> fromList
        [ renameAction opts (value, task)
        , doneAction opts (value, task)
        , deleteAction opts (value, task)
        ]
  planActions = fromList [("In Tagesplan", planAction config Act (VikunjaTask task.id) task.title) | Just config ← [cfg]]
  move = ensureBucket opts task defaultProject defaultKanban
  subtasks ∷ Seq Text → Action
  subtasks titles =
    Ask ("Unteraufgabe (leere Zeile beendet)\n" <> foldMap (("\n- " <>) . typstText) titles) "" \case
      ""
        | null titles → Left "Noch keine Unteraufgabe eingegeben."
        | otherwise → Right (Act (traverse_ (createSubtask opts task) titles))
      title → Right (subtasks (titles |> title))

-- | A task's title and, if it has one, its description as plain text, in typst.
taskText ∷ Task → IO Text
taskText task = do
  body ← if Text.null task.description then pure "" else Text.strip <$> htmlToPlain task.description
  pure (typstText task.title <> if Text.null body then "" else "\n\n" <> typstText body)

renameAction, doneAction, deleteAction ∷ Options → (Value, Task) → (Text, Action)
renameAction opts (value, task) =
  ( "Umbenennen"
  , Ask "Neuer Titel" task.title \case
      "" → Left "Der Titel darf nicht leer sein."
      newTitle → Right (Update (ensureChange opts task (setTitle newTitle) value))
  )
doneAction opts (value, task) = ("Erledigt", Act (ensureChange opts task markDone value))
deleteAction opts (_, task) = ("Löschen", Choose "Wirklich löschen?" (one ("Löschen", Act (deleteTask opts task))))

postponeUntil ∷ Options → (Value, Task) → Day → IO ()
postponeUntil opts (value, task) day = do
  let start = LocalTime day midnight
  current ← getCurrentTimeZone
  tz ← getTimeZone (localTimeToUTC current start)
  ensureChange opts task (setStartDate (ZonedTime start tz)) value

postponeBy ∷ Options → (Value, Task) → Integer → IO ()
postponeBy opts vt n = do
  today ← localDay . zonedTimeToLocalTime <$> getZonedTime
  postponeUntil opts vt (addDays n today)

htmlToPlain ∷ Text → IO Text
htmlToPlain input =
  readProcess
    ( setStdin
        (byteStringInput (LBS.fromStrict (encodeUtf8 input)))
        (Process.proc "pandoc" ["-f", "html", "-t", "plain", "--wrap=none"])
    )
    <&> \case
      (ExitSuccess, out, _) → decodeUtf8 (LBS.toStrict out)
      _ → input
