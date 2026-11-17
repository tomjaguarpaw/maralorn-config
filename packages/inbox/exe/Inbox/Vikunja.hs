-- | Vikunja tasks: the inbox filter's items, which get scheduled and placed below a parent task, and
--   the unsortiert filter's items, which get placed below a parent task.
module Inbox.Vikunja (vikunjaInboxItems, vikunjaUnsortedItems, vikunjaKey, newTodo) where

import Data.Aeson (Result (..), Value, fromJSON)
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
import Inbox (Action (..), Item (..), parseDay, typstText)
import Network.Wreq (Options)
import Relude
import System.Exit (ExitCode (..))
import System.Process.Typed (byteStringInput, readProcess, setStdin)
import System.Process.Typed qualified as Process
import Vikunja

-- | Ask for a title and create a task with it in the Vikunja inbox.
newTodo ∷ Options → Action
newTodo opts =
  Ask "Neues Todo" "" \case
    "" → Left "Der Titel darf nicht leer sein."
    title → Right (Act (createTask opts NewTask{title, description = ""}))

-- | The tasks of the inbox filter.
vikunjaInboxItems ∷ Options → IO (Seq Item)
vikunjaInboxItems opts = fmap (taskItem opts) <$> fetchAll (MkQuery opts [i|#{url}/projects/-2/tasks|] False)

-- | The 'Item.key' of a Vikunja task's item.
vikunjaKey ∷ Int → Text
vikunjaKey n = "vikunja:" <> show n

-- | The tasks of the unsortiert filter, to be placed below a parent task.
vikunjaUnsortedItems ∷ Options → IO (Seq Item)
vikunjaUnsortedItems opts = fmap (unsortedItem opts) <$> fetchAll (MkQuery opts [i|#{url}/projects/-3/tasks|] False)

unsortedItem ∷ Options → (Value, Task) → Item
unsortedItem opts (value, task) =
  MkItem
    { key = vikunjaKey task.id
    , version = show task.updated
    , open = (,actions) <$> taskText task
    }
 where
  actions =
    fromList
      [
        ( "Einsortieren"
        , Load parentQuestion (parentOptions (Act . setParent opts task) task <$> fetchOpenTasks opts)
        )
      ]
      <> fromList
        [ renameAction opts (unsortedItem opts) (value, task)
        , doneAction opts (value, task)
        , deleteAction opts (value, task)
        ]

parentQuestion ∷ Text
parentQuestion = "Unter welche Aufgabe?"

-- | The options for finding the new parent of the task by walking down the task tree, each
--   continuing with the action for it. The top lists the tasks without an open parent that have
--   open subtasks or are categories, and “Suchen” for any task; every further step offers the
--   task chosen above itself and its open subtasks.
parentOptions ∷ (Task → Action) → Task → Seq Task → Seq (Text, Action)
parentOptions pick self tasks = levelOptions []
 where
  excluded = descendants self tasks
  candidates = Seq.filter (\t → t.id /= self.id && t.id `Set.notMember` excluded) tasks
  known = Set.fromList (toList ((.id) <$> candidates))
  children = Map.fromListWith (<>) [(p, one t) | t ← toList candidates, p ← openParents t, Set.member p known]
  isTop t = not (any (`Set.member` known) (openParents t)) && (Map.member t.id children || isCategory t)
  level path = Choose (question path) (levelOptions path)
  levelOptions path =
    fromList
      ( [("Eine Ebene hoch", level rest) | _ : rest ← [path]]
          <> [("Hierher", pick t) | t : _ ← [path]]
          <> [("Suchen", parentSearch pick self tasks) | null path]
      )
      <> fmap (entry path) (Seq.sortOn (.title) (maybe (Seq.filter isTop candidates) below (viaNonEmpty head path)))
  below t = Map.findWithDefault mempty t.id children
  entry path t
    | Map.member t.id children = (t.title <> " ›", level (t : path))
    | otherwise = (t.title, pick t)
  question path =
    parentQuestion
      <> if null path then "" else "\n\n" <> typstText (Text.intercalate " › " (reverse ((.title) <$> path)))

-- | Find the new parent of the task by its path in the task tree and continue with the action for it.
parentSearch ∷ (Task → Action) → Task → Seq Task → Action
parentSearch pick self tasks =
  Search parentQuestion (fmap pick <$> parentChoices self tasks)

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

taskItem ∷ Options → (Value, Task) → Item
taskItem opts (value, task) =
  MkItem
    { key = vikunjaKey task.id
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
      , ("Einplanen", Choose "In welche Spalte?" (fmap schedule <$> scheduleBucketNames))
      , ("Unteraufgaben anlegen", subtasks mempty)
      ]
      <> fromList
        [ renameAction opts (taskItem opts) (value, task)
        , doneAction opts (value, task)
        , deleteAction opts (value, task)
        ]
  move = ensureBucket opts task defaultProject defaultKanban
  schedule b
    | null (openParents task) =
        Load
          parentQuestion
          (parentOptions (\parent → Act (setParent opts task parent >> void (move b))) task <$> fetchOpenTasks opts)
    | otherwise = Act (void (move b))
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

renameAction ∷ Options → ((Value, Task) → Item) → (Value, Task) → (Text, Action)
renameAction opts build (value, task) =
  ( "Umbenennen"
  , Ask "Neuer Titel" task.title \case
      "" → Left "Der Titel darf nicht leer sein."
      newTitle →
        let edited = setTitle newTitle value
         in case fromJSON edited of
              Error err → Left (toText err)
              Success renamed → Right (Edit (build (edited, renamed)) (changeTask opts task.id (setTitle newTitle)))
  )

doneAction, deleteAction ∷ Options → (Value, Task) → (Text, Action)
doneAction opts (_, task) = ("Erledigt", Act (changeTask opts task.id markDone))
deleteAction opts (_, task) = ("Löschen", Choose "Wirklich löschen?" (one ("Löschen", Act (deleteTask opts task))))

postponeUntil ∷ Options → (Value, Task) → Day → IO ()
postponeUntil opts (_, task) day = do
  let start = LocalTime day midnight
  current ← getCurrentTimeZone
  tz ← getTimeZone (localTimeToUTC current start)
  changeTask opts task.id (setStartDate (ZonedTime start tz))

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
