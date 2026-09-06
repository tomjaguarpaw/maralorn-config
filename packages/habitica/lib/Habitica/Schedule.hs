module Habitica.Schedule
  ( Schedule (..)
  , isToCreate
  , rotationSlot
  , periodName
  )
where

import Data.Aeson.TH (deriveFromJSON)
import Data.Time
  ( Day
  , DayOfWeek
  , dayOfWeek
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
  deriving stock (Show, Eq)

$(deriveFromJSON singleFieldOptions ''Schedule)

-- | Whether a todo on this schedule is to be created on the given day.
isToCreate ∷ Day → Schedule → Bool
isToCreate day = \case
  Weekly weekday → dayOfWeek day == weekday
  -- 'fromGregorian' clips an out-of-range day, so @Monthly 31@ falls on the
  -- 28th or 29th in February rather than never coming up at all.
  Monthly wanted → day == fromGregorian year month wanted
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

-- | Counts the periods this day falls into. Increases by exactly one from one
-- creation day to the next, and unlike an ISO week number it does not restart at
-- the turn of the year.
periodIndex ∷ Schedule → Day → Int
periodIndex schedule day = case schedule of
  Weekly _ → fromInteger (toModifiedJulianDay day `div` 7)
  Monthly _ → fromInteger year * 12 + month
 where
  (year, month, _) = toGregorian day
