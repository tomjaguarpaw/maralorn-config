module Habitica.Schedule
  ( Schedule (..)
  , isToCreate
  , rotationSlot
  , periodName
  )
where

import Data.Aeson (FromJSON (..), genericParseJSON)
import Data.Time
  ( Day
  , DayOfWeek
  , dayOfWeek
  , diffDays
  , fromGregorian
  , toGregorian
  , toModifiedJulianDay
  )
import Habitica.Json (singleFieldOptions)
import Relude

-- | How often a todo is created, and on which day.
data Schedule
  = -- | Every week on this weekday.
    Weekly DayOfWeek
  | -- | Every month on this day, clipped to the length of short months.
    Monthly Int
  | -- | Every few weeks, on the weekday of 'start'. The cycle runs both ways from
    -- 'start', so any past or future creation day can serve as it.
    EveryWeeks
      { every ∷ Int
      -- ^ Weeks from one creation to the next; at least 1.
      , start ∷ Day
      -- ^ A day on which the todo is created; its turn in the rotation is the first slot.
      }
  deriving stock (Show, Eq, Generic)

instance FromJSON Schedule where
  parseJSON =
    genericParseJSON singleFieldOptions >=> \case
      EveryWeeks{every} | every < 1 → fail "every_weeks needs every to be at least 1"
      schedule → pure schedule

-- | Whether a todo on this schedule is to be created on the given day.
isToCreate ∷ Day → Schedule → Bool
isToCreate day = \case
  Weekly weekday → dayOfWeek day == weekday
  -- 'fromGregorian' clips an out-of-range day, so @Monthly 31@ falls on the
  -- 28th or 29th in February rather than never coming up at all.
  Monthly wanted → day == fromGregorian year month wanted
  EveryWeeks{every, start} → diffDays day start `mod` (7 * toInteger every) == 0
 where
  (year, month, _) = toGregorian day

-- | The slot whose turn it is on the given day, empty when there are none. The
-- turn follows the calendar rather than the previous creation, so a period skipped
-- because the last todo was still open passes the turn on.
rotationSlot ∷ Schedule → Day → [[a]] → [a]
rotationSlot schedule day slots
  | null slots = []
  | otherwise = fromMaybe [] (slots !!? (periodIndex schedule day `mod` length slots))

-- | The period a todo on this schedule belongs to, in German accusative.
periodName ∷ Schedule → Text
periodName = \case
  Weekly _ → "diese Woche"
  Monthly _ → "diesen Monat"
  EveryWeeks{every} → "diese " <> show every <> " Wochen"

-- | Counts the periods this day falls into. Increases by exactly one from one
-- creation day to the next, and unlike an ISO week number it does not restart at
-- the turn of the year.
periodIndex ∷ Schedule → Day → Int
periodIndex schedule day = case schedule of
  Weekly _ → fromInteger (toModifiedJulianDay day `div` 7)
  Monthly _ → fromInteger year * 12 + month
  EveryWeeks{every, start} → fromInteger (diffDays day start `div` (7 * toInteger every))
 where
  (year, month, _) = toGregorian day
