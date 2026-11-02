-- | Vikunja tasks as queues: the inbox filter, and the unsortiert filter, whose tasks get
--   placed below a parent task.
module Inbox.Vikunja (vikunjaInbox, vikunjaUnsorted) where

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
  )
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Inbox (Action (..), Item (..), Queue (..), typstText)
import Network.Wreq (Options)
import Relude
import System.Exit (ExitCode (..))
import System.Process.Typed (byteStringInput, readProcess, setStdin)
import System.Process.Typed qualified as Process
import Vikunja

vikunjaInbox ∷ Options → Queue
vikunjaInbox opts =
  MkQueue
    { name = "Vikunja-Inbox"
    , fetch = fmap (taskItem opts) <$> fetchAll (MkQuery opts [i|#{url}/projects/-2/tasks|] False)
    }

-- | The tasks of the unsortiert filter, to be placed below a parent task.
vikunjaUnsorted ∷ Options → Queue
vikunjaUnsorted opts =
  MkQueue
    { name = "Vikunja-Unsortiert"
    , fetch = fmap (unsortedItem opts) <$> fetchAll (MkQuery opts [i|#{url}/projects/-3/tasks|] False)
    }

unsortedItem ∷ Options → (Value, Task) → Item
unsortedItem opts (value, task) =
  MkItem
    { key = "vikunja:" <> show task.id
    , open = (,actions) <$> taskText task
    }
 where
  actions =
    fromList
      [
        ( "Einsortieren"
        , Load (parentSearch opts task <$> fetchOpenTasks opts)
        )
      , renameAction opts (value, task)
      , doneAction opts (value, task)
      , deleteAction opts (value, task)
      ]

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

taskItem ∷ Options → (Value, Task) → Item
taskItem opts (value, task) =
  MkItem
    { key = "vikunja:" <> show task.id
    , open = (,actions) <$> taskText task
    }
 where
  actions =
    fromList
      [ ("Vielleicht", Act (void (move maybeBucket)))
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
      , renameAction opts (value, task)
      , doneAction opts (value, task)
      , deleteAction opts (value, task)
      ]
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

parseDay ∷ Text → Either Text Day
parseDay = maybeToRight "Kein Datum im Format JJJJ-MM-TT." . iso8601ParseM . toString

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
