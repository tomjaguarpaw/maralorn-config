module Control.Arrow.Loop (untilLeftState, untilLeft, untilJust, loopAgain, loopExit) where

import Control.Arrow (Arrow (..))
import Data.Profunctor (Cochoice (..))
import Relude

-- | Run the step with a fixed input @i@ and a changing state @s@ until it returns 'Left'.
untilLeftState ∷ (Arrow arr, Cochoice arr) ⇒ arr (i, s) (Either o s) → arr (i, s) o
untilLeftState = \f → unleft (arr (either id id) >>> (arr fst &&& f) >>> arr \(i, res) → (i,) <$> res)

-- | Run the step until it returns 'Left', feeding each 'Right' back in as the next input.
untilLeft ∷ (Arrow arr, Cochoice arr) ⇒ arr i (Either o i) → arr i o
untilLeft = \f → arr ((),) >>> untilLeftState (arr snd >>> f)

-- | Run the step on the same input until it returns 'Just'.
untilJust ∷ (Arrow arr, Cochoice arr) ⇒ arr i (Maybe o) → arr i o
untilJust = \f → arr (,()) >>> untilLeftState (arr fst >>> f >>> arr (maybe (Right ()) Left))

-- | Inside 'untilJust': go round again.
loopAgain ∷ Arrow arr ⇒ arr () (Maybe a)
loopAgain = arr (const Nothing)

-- | Inside 'untilJust': stop with this result.
loopExit ∷ Arrow arr ⇒ arr a (Maybe a)
loopExit = arr Just
