-- | The Vikunja inbox as a queue: the tasks of the inbox filter.
module Inbox.Vikunja (vikunjaInbox) where

import Data.Aeson (Value)
import Data.ByteString.Lazy qualified as LBS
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

taskItem ∷ Options → (Value, Task) → Item
taskItem opts (value, task) =
  MkItem
    { key = "vikunja:" <> show task.id
    , describe = do
        body ← if Text.null task.description then pure "" else Text.strip <$> htmlToPlain task.description
        pure $ typstText task.title <> if Text.null body then "" else "\n\n" <> typstText body
    , actions =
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
                  <> one ("Datum eingeben", Ask "Datum (JJJJ-MM-TT)" (fmap (postponeUntil opts (value, task)) . parseDay))
            )
          , ("Einplanen", Choose "In welche Spalte?" (fmap (\b → Act (void (move b))) <$> scheduleBucketNames))
          , ("Erledigt", Act (ensureChange opts task markDone value))
          , ("Löschen", Choose "Wirklich löschen?" (one ("Löschen", Act (deleteTask opts task))))
          ]
    }
 where
  move = ensureBucket opts task defaultProject defaultKanban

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
