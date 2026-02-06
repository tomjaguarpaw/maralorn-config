{-# LANGUAGE PatternSynonyms #-}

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
  , addDays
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
import Data.Time.Format (formatTime)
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
import Text.Printf (printf)

data KlogLog = MkKlogLog
  { records :: Maybe (Seq KlogDay)
  , errors :: Maybe (Seq KlogError)
  }
  deriving stock Generic
  deriving FromJSON via (Generically KlogLog)

data KlogError = MkKlogError
  { line :: Int
  , column :: Int
  , length :: Int
  , title :: Text
  , details :: Text
  , file :: Text
  }
  deriving stock Generic
  deriving FromJSON via (Generically KlogError)

data KlogDay = MkKlogDay
  { date :: Date
  , diff_mins :: Int
  , total_mins :: Nat
  , should_total :: Text
  , entries :: [KlogEntry]
  }
  deriving stock Generic
  deriving FromJSON via (Generically KlogDay)

newtype KlogEntry = MkKlogEntry
  { end :: Maybe Text
  }
  deriving stock Generic
  deriving FromJSON via (Generically KlogEntry)

newtype Date = MkDate {un :: Day} deriving newtype (Eq, Ord, Show)

instance FromJSON Date where
  parseJSON = withText "date" (fmap MkDate . parseTimeM True defaultTimeLocale "%F" . toString)

warnings :: MonadHeadlessApp t m => Env -> Dynamic t Modes -> m (Dynamic t [Warning])
warnings env mode = do
  tick <-
    liftIO (which "klog") >>= \case
      Nothing -> pure never
      Just _ -> do
        bkmrk <- liftIO $ decodeUtf8 <$> (Shh.exe "klog" "bk" "info" "@default" |> captureTrim)
        update <- FileWatch.watchFile env (takeDirectory bkmrk) (takeFileName bkmrk)
        hourly <- tickEvent 360 -- Every 6 minutes is one decile of an hour
        pb <- getPostBuild
        pure $ taggedAndUpdated work_mode $ leftmost [update, hourly, pb]
  ev <- performEventThreaded env tick getRecords
  holdDyn Empty ev <&> zipDynWith mode_filter mode
 where
  work_mode = snd <$> mode
  mode_filter =
    fst >>> \case
      DND -> const []
      Normal -> id
      Sort -> id

klogError :: [Text] -> Warning
klogError = mkWarning (Text "Klogfehler")

getRecords :: WorkMode -> IO [Warning]
getRecords work_mode = runEff_ $ \io -> withEarlyReturn $ \r -> do
  (exit_code, entries_bs) <-
    effIO io $
      catchAny
        ((0,) <$> (Shh.exe "klog" "json" "-n" |> captureTrim))
        (const (pipe (exitCode (Shh.exe "klog" "json") &!> StdOut) captureTrim))
  entries <- case Aeson.eitherDecode' @KlogLog entries_bs of
    Right (MkKlogLog{errors = Just errs}) ->
      returnEarly r $
        klogError
          <$> toList (errs <&> \e -> ["Klogfehler: " <> e.title, " line: " <> show e.line, e.details, "file: " <> e.file])
    Right (MkKlogLog{records = Just recs}) -> pure $ toMapOf (folded % ito (\x -> (x.date, x))) recs
    Left err | exit_code == 0 -> returnEarly r [klogError ["Klogparsefehler:", toText err]]
    _ -> returnEarly r [klogError ("Klogfehler:" : Text.lines (decodeUtf8 entries_bs))]

  local_now <- zonedTimeToLocalTime <$> effIO io getZonedTime
  let today = localDay local_now
      last_7_days = MkDate . flip addDays today <$> [-6 .. 0]
      missing =
        last_7_days & mapMaybe \day -> case Map.lookup day entries of
          Nothing -> Just $ mkWarning Count [[i|Kein Eintrag für #{day}|]]
          Just e | not (Text.isSuffixOf "!" e.should_total) -> Just $ mkWarning Count [[i|Keine Zielzeit für #{day}|]]
          Just e | e.should_total /= "0m!" && e.total_mins == 0 -> Just $ mkWarning Count [[i|Keine Zeiteinträge für #{day}|]]
          _ -> Nothing
      sums =
        fforMaybe (intervals today) $
          fmap (mkWarning None . one . Text.intercalate " " . toList)
            . nonEmpty
            . fmap \(f, t, name) ->
              let
                c = sum $ (.diff_mins) <$> Map.filter (\e -> f <= e.date.un && t >= e.date.un) entries
                goal_week_h = calculateWeekGoal today entries
                goal_str = if name == "Gesamt" then [i| Wochenarbeitsziel: #{formatGoal goal_week_h}|] else ""
               in
                [i|#{name}: #{intToDouble ((c * 10) `div` 60) / 10}#{goal_str}|]

      isWorkday d = d.should_total /= "0m!"
      isRunning =
        any (\x -> x.end == Just (toText $ formatTime defaultTimeLocale "%02H:%02M" local_now))
          . (.entries)
      mk_today_entry klog_today
        | isRunning klog_today && work_mode /= Working =
            Just $ barWarning "Timetracking ohne Arbeitsmodus!"
        | not (isRunning klog_today) && work_mode == Working = Just $ mkWarning Count ["Arbeitsmodus ohne Timetracking!"]
        | isWorkday klog_today && isRunning klog_today = Just msg
        | otherwise = Nothing
       where
        goal_week_h = calculateWeekGoal today entries
        goal_today_h = calculateGoalToday today goal_week_h entries
        goal_mins = round (goal_today_h * 60)
        total_mins_today = toInteger klog_today.total_mins
        msg =
          barWarning $
            if total_mins_today >= goal_mins
              then "Feierabend!"
              else
                toText $
                  formatTime defaultTimeLocale "Feierabend: %H:%02M" $
                    timeOfDayToTime local_now.localTimeOfDay + secondsToDiffTime (60 * (goal_mins - total_mins_today))
      today_entry = Map.lookup (MkDate today) entries >>= mk_today_entry
  pure (toList today_entry <> missing <> sums)

formatGoal :: Double -> String
formatGoal g = printf "%.1fh" g

calculateWeekGoal :: Day -> Map Date KlogDay -> Double
calculateWeekGoal today entries =
  let
    sunday = weekFirstDay Sunday today
    all_entries = Map.toList entries
    overtimeBeforeThisWeek = sum [intToDouble entry.diff_mins / 60 | (MkDate date, entry) <- all_entries, date < sunday]
    differenceTo20 = 20 - overtimeBeforeThisWeek
   in
    min 45 (max 35 (40 + 0.5 * differenceTo20))

calculateGoalToday :: Day -> Double -> Map Date KlogDay -> Double
calculateGoalToday today weeklyGoalHours entries =
  let
    sunday = weekFirstDay Sunday today
    all_entries = Map.toList entries

    workedThisWeekBeforeToday =
      sum
        [intToDouble (fromIntegral entry.total_mins) / 60 | (MkDate date, entry) <- all_entries, date >= sunday && date < today]

    isWorkdayDay d = dayOfWeek d `notElem` [Saturday, Sunday]
    numRemaining = length [() | d <- [today .. addDays 6 sunday], isWorkdayDay d]

    goalTodayHours =
      if numRemaining <= 0
        then weeklyGoalHours - workedThisWeekBeforeToday
        else min 10 ((weeklyGoalHours - workedThisWeekBeforeToday) / fromIntegral numRemaining)
   in
    goalTodayHours

barWarning :: Text -> Warning
barWarning t = mkWarning (Text t) mempty

mkWarning :: BarDisplay -> [Text] -> Warning
mkWarning warn desc =
  MkWarning
    { description = desc
    , heading = "Überstunden"
    , barDisplay = warn
    , group = toEnum 0xf4ed -- nf-oct-log
    , subgroup = Nothing
    }

intervals :: Day -> [[(Day, Day, Text)]]
intervals today =
  [ [(toEnum 0, today, "Gesamt")]
  , ( reverse
        [ sunday
        .. today
        ]
        <&> \x -> (x, x, toText $ formatTime defaultTimeLocale "%a" (dayOfWeek x))
    )
  ,
    [ (sunday, today, "Diese Woche")
    , (addDays (-7) sunday, pred sunday, "Letzte Woche")
    ]
  , [0 .. 5] <&> \d ->
      ( MonthDay (addMonths (-d) mnth) 1
      , min today (pred $ MonthDay (addMonths (1 - d) mnth) 1)
      , toText $ formatTime defaultTimeLocale "%b" (MonthDay (addMonths (-d) mnth) 1)
      )
  ]
 where
  MonthDay mnth _ = today
  sunday = weekFirstDay Sunday today
