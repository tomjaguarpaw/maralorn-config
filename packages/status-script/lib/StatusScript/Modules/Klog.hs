module StatusScript.Modules.Klog (warnings) where

import Bluefin.EarlyReturn (returnEarly, withEarlyReturn)
import Bluefin.Eff (runEff_)
import Bluefin.IO (effIO)
import Control.Exception.Safe (catchAny)
import Data.Aeson (FromJSON (parseJSON), withText)
import Data.Aeson qualified as Aeson
import Data.Map.Optics (toMapOf)
import Data.Map.Strict qualified as Map
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time
  ( Day
  , DayOfWeek (..)
  , LocalTime (..)
  , TimeOfDay (..)
  , addDays
  , addLocalTime
  , dayOfWeek
  , defaultTimeLocale
  , getZonedTime
  , localDay
  , parseTimeM
  , secondsToDiffTime
  , timeOfDayToTime
  , weekFirstDay
  , zonedTimeToLocalTime
  )
import Data.Time.Calendar.Month (addMonths, pattern MonthDay)
import Data.Time.Format qualified as Time
import GHC.Generics (Generically (..))
import Numeric.Extra (intToDouble)
import Optics hiding ((|>))
import Reflex hiding (mapMaybe)
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import Shh hiding ((>>>))
import StatusScript.Env
import StatusScript.FileWatch qualified as FileWatch
import StatusScript.Mode
import StatusScript.ReflexUtil
import StatusScript.Warnings
import System.FilePath (takeDirectory, takeFileName)
import System.Which (which)

data KlogLog = MkKlogLog
  { records ∷ Maybe (Seq KlogDay)
  , errors ∷ Maybe (Seq KlogError)
  }
  deriving stock Generic
  deriving FromJSON via (Generically KlogLog)

data KlogError = MkKlogError
  { line ∷ Int
  , column ∷ Int
  , length ∷ Int
  , title ∷ Text
  , details ∷ Text
  , file ∷ Text
  }
  deriving stock Generic
  deriving FromJSON via (Generically KlogError)

data KlogDay = MkKlogDay
  { date ∷ Date
  , diff_mins ∷ Int
  , total_mins ∷ Nat
  , should_total ∷ Text
  , entries ∷ [KlogEntry]
  }
  deriving stock Generic
  deriving FromJSON via (Generically KlogDay)

data KlogEntry = MkKlogEntry
  { end ∷ Maybe Text
  , start ∷ Maybe Text
  }
  deriving stock Generic
  deriving FromJSON via (Generically KlogEntry)

newtype Date = MkDate {un ∷ Day} deriving newtype (Eq, Ord, Show)

instance FromJSON Date where
  parseJSON = withText "date" (fmap MkDate . parseTimeM True defaultTimeLocale "%F" . toString)

warnings ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Modes → m (Dynamic t [Warning])
warnings env mode = do
  let work_mode = snd <$> mode
  let mode_filter = \case
        (_, Holiday) → const []
        (DND, _) → const []
        (Normal, _) → id
  tick ←
    liftIO (which "klog") >>= \case
      Nothing → pure never
      Just _ → do
        bkmrk ← liftIO $ decodeUtf8 <$> (Shh.exe "klog" "bk" "info" "@default" |> captureTrim)
        update ← FileWatch.watchFile env (takeDirectory bkmrk) (takeFileName bkmrk)
        hourly ← tickEvent 360 -- Every 6 minutes is one decile of an hour
        pb ← getPostBuild
        pure $ taggedAndUpdated work_mode $ leftmost [update, hourly, pb]
  ev ← performEventThreaded env tick getRecords
  holdDyn Empty ev <&> zipDynWith mode_filter mode

klogError ∷ [Text] → Warning
klogError = mkWarning (Text "Klogfehler")

getRecords ∷ WorkMode → IO [Warning]
getRecords work_mode = runEff_ $ \io → withEarlyReturn $ \r → do
  (exit_code, entries_bs) ←
    effIO io $
      catchAny
        ((0,) <$> (Shh.exe "klog" "json" "-n" |> captureTrim))
        (const (pipe (exitCode (Shh.exe "klog" "json") &!> StdOut) captureTrim))
  entries ← case Aeson.eitherDecode' @KlogLog entries_bs of
    Right (MkKlogLog{errors = Just errs}) →
      returnEarly r $
        klogError
          <$> toList (errs <&> \e → ["Klogfehler: " <> e.title, " line: " <> show e.line, e.details, "file: " <> e.file])
    Right (MkKlogLog{records = Just recs}) → pure $ toMapOf (folded % ito (\x → (x.date, x))) recs
    Left err | 0 ← exit_code → returnEarly r [klogError ["Klogparsefehler:", toText err]]
    _ → returnEarly r [klogError ("Klogfehler:" : Text.lines (decodeUtf8 entries_bs))]

  local_now ← zonedTimeToLocalTime <$> effIO io getZonedTime
  let today = localDay local_now
  let last_day = if (localTimeOfDay local_now).todHour < morningHour then -1 else 0
  let last_7_days = MkDate . flip addDays today <$> [-6 .. last_day]
  let missing =
        last_7_days & mapMaybe \day → case Map.lookup day entries of
          Just e | not (Text.isSuffixOf "!" e.should_total) → Just $ mkWarning Count [[i|Keine Zielzeit für #{day}|]]
          Just e | e.should_total /= "0m!" && e.total_mins == 0 → Just $ mkWarning Count [[i|Keine Zeiteinträge für #{day}|]]
          Nothing | isWorkDate day.un → Just $ mkWarning Count [[i|Kein Eintrag für #{day}|]]
          _ → Nothing

  let goal_week = calculateWeekGoal today entries
  let goal_today = calculateGoalToday today goal_week entries
  let goal_tomorrow = calculateGoalToday (addDays 1 today) goal_week entries

  let sums =
        fforMaybe (intervals today) $
          fmap (mkWarning None . one . Text.intercalate " " . toList)
            . nonEmpty
            . fmap \(f, t, name) → do
              let c = sum $ (.diff_mins) <$> Map.filter (\e → f <= e.date.un && t >= e.date.un) entries
              [i|#{name}: #{formatDifference (roundMinutes c)}|]
  let isWorkday d = klogShould d /= 0
  let timePred prd timeStr = maybe False prd (parseTimeM True defaultTimeLocale "%-H:%M" . toString =<< timeStr)
  let isRunning =
        any
          ( \x →
              timePred (>= localTimeOfDay (addLocalTime (-60) local_now)) x.end
                && timePred (<= localTimeOfDay local_now) x.start
          )
          . (.entries)
  let klog_today = fromMaybe (MkKlogDay (MkDate today) 0 0 "0m!" []) $ Map.lookup (MkDate today) entries
  let total_mins_today = fromIntegral klog_today.total_mins
  let msg
        | total_mins_today >= goal_today = barWarning "Feierabend!"
        | otherwise =
            mkWarning None $
              one $
                formatTime "Feierabend: %-H:%02M" $
                  timeOfDayToTime local_now.localTimeOfDay + secondsToDiffTime (fromIntegral $ 60 * (goal_today - total_mins_today))
  let today_entry
        | isRunning klog_today && work_mode /= Working =
            Just $ barWarning "Timetracking ohne Arbeitsmodus!"
        | not (isRunning klog_today), Working ← work_mode = Just $ barWarning "Arbeitsmodus ohne Timetracking!"
        | isWorkday klog_today && isRunning klog_today = Just msg
        | otherwise = Nothing
  let sunday = weekFirstDay Sunday today
  let workedThisWeek =
        sum
          [fromIntegral entry.total_mins | (MkDate date, entry) ← Map.toList entries, date >= sunday && date <= today]
  let planEntry =
        [ mkWarning
            None
            [ [i|Woche: #{roundMinutes workedThisWeek}/#{roundMinutes goal_week}, Heute: #{roundMinutes total_mins_today}/#{roundMinutes goal_today}, Morgen: 0.0/#{roundMinutes goal_tomorrow}|]
            ]
        ]
  pure (toList today_entry <> missing <> planEntry <> sums)

roundMinutes ∷ Int → Double
roundMinutes c = intToDouble ((c * 10) `div` 60) / 10

formatDifference ∷ Double → Text
formatDifference c = if c > 0 then [i|+#{c}|] else show c

klogShould ∷ KlogDay → Int
klogShould entry = fromIntegral entry.total_mins - entry.diff_mins

calculateWeekGoal ∷ Day → Map Date KlogDay → Int
calculateWeekGoal = \today entries → do
  let sunday = weekFirstDay Sunday today
  let all_entries = Map.toList entries
  let overtimeBeforeThisWeek = sum [entry.diff_mins | (MkDate date, entry) ← all_entries, date < sunday]
  let workThisWeek = minutesToHours $ sum $ shouldDate entries <$> [sunday .. addDays 6 sunday]
  let differenceToTarget = targetLead - minutesToHours overtimeBeforeThisWeek
  hoursToMinutes (workThisWeek + min (workThisWeek / 8) (max (-(workThisWeek / 8)) (differenceToTarget / 3)))

targetLead ∷ Double
targetLead = 40

minutesToHours ∷ Int → Double
minutesToHours = (/ 60) . intToDouble

hoursToMinutes ∷ Double → Int
hoursToMinutes = round . (* 60)

calculateGoalToday ∷ Day → Int → Map Date KlogDay → Int
calculateGoalToday today weeklyGoal entries = do
  let sunday = weekFirstDay Sunday today
  let all_entries = Map.toList entries
  let workedThisWeekBeforeToday =
        sum
          [fromIntegral entry.total_mins | (MkDate date, entry) ← all_entries, date >= sunday && date < today]
  let shouldRemaining = shouldDate entries <$> [today .. addDays 6 sunday]
  let raw_expected =
        shouldDate entries today
          + (weeklyGoal - workedThisWeekBeforeToday - sum shouldRemaining)
          `div` fromIntegral (length $ filter (> 0) shouldRemaining)
  let is_work_day = shouldDate entries today > 0
  if is_work_day then min 600 raw_expected else 0

shouldDate ∷ Map Date KlogDay → Day → Int
shouldDate entries d =
  maybe (if isWorkDate d then hoursToMinutes 8 else 0) klogShould $
    Map.lookup (MkDate d) entries

morningHour ∷ Int
morningHour = 5

isWorkDate ∷ Day → Bool
isWorkDate d = dayOfWeek d `notElem` [Saturday, Sunday]

barWarning ∷ Text → Warning
barWarning t = mkWarning (Text t) mempty

mkWarning ∷ BarDisplay → [Text] → Warning
mkWarning warn desc =
  MkWarning
    { description = desc
    , heading = "Überstunden"
    , barDisplay = warn
    , group = toEnum 0xf4ed -- nf-oct-log
    , subgroup = Nothing
    }

intervals ∷ Day → [[(Day, Day, Text)]]
intervals today = do
  let MonthDay mnth _ = today
  let sunday = weekFirstDay Sunday today
  [ [(toEnum 0, pred sunday, "Gesamt vor dieser Woche")]
    , ( reverse [sunday .. today]
          <&> \x → (x, x, formatTime "%a" (dayOfWeek x))
      )
    , [(sunday, today, "Diese Woche"), (addDays (-7) sunday, pred sunday, "Letzte Woche")]
    , [0 .. 3] <&> \d →
        ( MonthDay (addMonths (-d) mnth) 1
        , min today (pred $ MonthDay (addMonths (1 - d) mnth) 1)
        , formatTime "%b" (MonthDay (addMonths (-d) mnth) 1)
        )
    ]

formatTime ∷ Time.FormatTime t ⇒ String → t → Text
formatTime f t = toText $ Time.formatTime defaultTimeLocale f t
