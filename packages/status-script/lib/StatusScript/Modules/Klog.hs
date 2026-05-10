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

data KlogEntry = MkKlogEntry
  { end :: Maybe Text
  , start :: Maybe Text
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
    \case
      (_, Holiday) -> const []
      (DND, _) -> const []
      (Normal, _) -> id
      (Sort, _) -> id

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
          Just e | not (Text.isSuffixOf "!" e.should_total) -> Just $ mkWarning Count [[i|Keine Zielzeit für #{day}|]]
          Just e | e.should_total /= "0m!" && e.total_mins == 0 -> Just $ mkWarning Count [[i|Keine Zeiteinträge für #{day}|]]
          Nothing | isWorkDate day.un -> Just $ mkWarning Count [[i|Kein Eintrag für #{day}|]]
          _ -> Nothing

      goal_week = calculateWeekGoal today entries
      goal_today = calculateGoalToday today goal_week entries
      goal_tomorrow = calculateGoalToday (addDays 1 today) goal_week entries

      sums =
        fforMaybe (intervals today) $
          fmap (mkWarning None . one . Text.intercalate " " . toList)
            . nonEmpty
            . fmap \(f, t, name) ->
              let
                c = sum $ (.diff_mins) <$> Map.filter (\e -> f <= e.date.un && t >= e.date.un) entries
               in
                [i|#{name}: #{formatDifference (roundMinutes c)}|]
      isWorkday d = klogShould d /= 0
      timePred prd timeStr = maybe False prd (parseTimeM True defaultTimeLocale "%-H:%M" . toString =<< timeStr)
      isRunning =
        any
          ( \x ->
              timePred (>= localTimeOfDay (addLocalTime (-60) local_now)) x.end
                && timePred (<= localTimeOfDay local_now) x.start
          )
          . (.entries)
      today_entry
        | isRunning klog_today && work_mode /= Working =
            Just $ barWarning "Timetracking ohne Arbeitsmodus!"
        | not (isRunning klog_today) && work_mode == Working = Just $ barWarning "Arbeitsmodus ohne Timetracking!"
        | isWorkday klog_today && isRunning klog_today = Just msg
        | otherwise = Nothing
      sunday = weekFirstDay Sunday today
      workedThisWeek =
        sum
          [fromIntegral entry.total_mins | (MkDate date, entry) <- Map.toList entries, date >= sunday && date <= today]
      total_mins_today = fromIntegral klog_today.total_mins
      msg =
        barWarning $
          if total_mins_today >= goal_today
            then "Feierabend!"
            else
              formatTime "Feierabend: %-H:%02M" $
                timeOfDayToTime local_now.localTimeOfDay + secondsToDiffTime (fromIntegral $ 60 * (goal_today - total_mins_today))
      klog_today = fromMaybe (MkKlogDay (MkDate today) 0 0 "0m!" []) $ Map.lookup (MkDate today) entries
      planEntry =
        [ mkWarning
            None
            [ [i|Woche: #{roundMinutes workedThisWeek}/#{roundMinutes goal_week}, Heute: #{roundMinutes total_mins_today}/#{roundMinutes goal_today}, Morgen: 0.0/#{roundMinutes goal_tomorrow}|]
            ]
        ]
  pure (toList today_entry <> missing <> planEntry <> sums)

roundMinutes :: Int -> Double
roundMinutes c = intToDouble ((c * 10) `div` 60) / 10

formatDifference :: Double -> Text
formatDifference c = if c > 0 then [i|+#{c}|] else show c

klogShould :: KlogDay -> Int
klogShould entry = fromIntegral entry.total_mins - entry.diff_mins

calculateWeekGoal :: Day -> Map Date KlogDay -> Int
calculateWeekGoal today entries =
  let
    sunday = weekFirstDay Sunday today
    all_entries = Map.toList entries
    overtimeBeforeThisWeek = sum [entry.diff_mins | (MkDate date, entry) <- all_entries, date < sunday]
    workThisWeek = minutesToHours $ sum $ shouldDate entries <$> [sunday .. addDays 6 sunday]
    differenceToTarget = targetLead - minutesToHours overtimeBeforeThisWeek
   in
    hoursToMinutes (workThisWeek + min (workThisWeek / 8) (max (-(workThisWeek / 8)) (differenceToTarget / 3)))

targetLead :: Double
targetLead = 40

minutesToHours :: Int -> Double
minutesToHours = (/ 60) . intToDouble

hoursToMinutes :: Double -> Int
hoursToMinutes = round . (* 60)

calculateGoalToday :: Day -> Int -> Map Date KlogDay -> Int
calculateGoalToday today weeklyGoal entries =
  let
    sunday = weekFirstDay Sunday today
    all_entries = Map.toList entries

    workedThisWeekBeforeToday =
      sum
        [fromIntegral entry.total_mins | (MkDate date, entry) <- all_entries, date >= sunday && date < today]

    shouldRemaining = [shouldDate entries d | d <- [today .. addDays 6 sunday]]
   in
    if shouldDate entries today > 0
      then
        min
          600
          ( shouldDate entries today
              + (weeklyGoal - workedThisWeekBeforeToday - sum shouldRemaining)
              `div` fromIntegral (length $ filter (> 0) shouldRemaining)
          )
      else 0

shouldDate :: Map Date KlogDay -> Day -> Int
shouldDate entries d =
  maybe (if isWorkDate d then hoursToMinutes 8 else 0) klogShould $
    Map.lookup (MkDate d) entries

isWorkDate :: Day -> Bool
isWorkDate d = dayOfWeek d `notElem` [Saturday, Sunday]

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
  [ [(toEnum 0, pred sunday, "Gesamt vor dieser Woche")]
  , ( reverse [sunday .. today]
        <&> \x -> (x, x, formatTime "%a" (dayOfWeek x))
    )
  , [(sunday, today, "Diese Woche"), (addDays (-7) sunday, pred sunday, "Letzte Woche")]
  , [0 .. 3] <&> \d ->
      ( MonthDay (addMonths (-d) mnth) 1
      , min today (pred $ MonthDay (addMonths (1 - d) mnth) 1)
      , formatTime "%b" (MonthDay (addMonths (-d) mnth) 1)
      )
  ]
 where
  MonthDay mnth _ = today
  sunday = weekFirstDay Sunday today

formatTime :: Time.FormatTime t => String -> t -> Text
formatTime f t = toText $ Time.formatTime defaultTimeLocale f t
