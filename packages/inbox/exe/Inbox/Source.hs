{-# LANGUAGE Arrows #-}

module Inbox.Source (Source (..), source, sourceWith) where

import Bluefin.Dialog (Dialog, Visible (..), effect, effectIO)
import Bluefin.IO (IOE, effIO)
import Bluefin.Reflex (build, buildAction, performEffEvent)
import Control.Arrow (returnA)
import Control.Concurrent.Async (async, link)
import Control.Concurrent.STM (check, registerDelay)
import Inbox (Loaded, attempt)
import Reflex (Dynamic, Event, Reflex, current, foldDyn, newTriggerEvent, sample, updated)
import Relude

-- | Data loaded in the background at the start, whenever a reload is requested and, if polled, every
--   few seconds.
data Source t a = MkSource
  { latest ∷ Dynamic t (Loaded a)
  -- ^ A failed load replaces only a failure, so data once loaded stays until a later load succeeds.
  , newest ∷ Dynamic t (Loaded a)
  -- ^ What the most recent load gave, a failure included, not combined with the data held.
  }

-- | Load in the background at the start, every given number of seconds and at each request, but only
--   while the dialog is 'Visible': a load falling due meanwhile waits for it; requests during a load
--   lead to one more load. An exception that 'attempt' does not describe ends the program.
source ∷ Reflex t ⇒ IOE e → Dynamic t Visible → Int → IO a → Dialog e t (Event t ()) (Source t a)
source io visible seconds = sourceWith io visible (Just seconds) const

-- | The results a thread delivers, each combined with the one held, and the action delivering one.
collected ∷ Reflex t ⇒ (o → o → o) → Dialog e t () (Dynamic t (Maybe o), o → IO ())
collected combine = effect \() → buildAction \r → do
  (finished, deliver) ← build r newTriggerEvent
  held ← build r (foldDyn (\new old → Just (maybe new (combine new) old)) Nothing finished)
  pure (held, deliver)

-- | The visibility as it changes, for a thread to wait on.
mirror ∷ Reflex t ⇒ IOE e → Dynamic t Visible → Dialog e t () (TVar Visible)
mirror io visible = effect \() → buildAction \r → do
  shown ← effIO io . newTVarIO =<< build r (sample (current visible))
  _ ← performEffEvent r (effIO io . atomically . writeTVar shown <$> updated visible)
  pure shown

-- | Wake the loading thread at each request.
requested ∷ Reflex t ⇒ IOE e → Dialog e t (Event t (), TMVar ()) ()
requested io = effect \(reloads, wake) → buildAction \r → do
  void (performEffEvent r (effIO io (void (atomically (tryPutTMVar wake ()))) <$ reloads))

-- | Like 'source', combining a successful load with the data held, e.g. to keep the good parts of
--   the last load; with 'Nothing' instead of the seconds it loads only at the start and on request.
sourceWith
  ∷ Reflex t ⇒ IOE e → Dynamic t Visible → Maybe Int → (a → a → a) → IO a → Dialog e t (Event t ()) (Source t a)
sourceWith io visible seconds merge load = proc reloads → do
  (held, deliver) ← collected keep ⤙ ()
  shown ← mirror io visible ⤙ ()
  wake ← effectIO io (uncurry startLoading) ⤙ (shown, deliver)
  requested io ⤙ (reloads, wake)
  returnA
    ⤙
      MkSource
        { latest = fmap fst <$> held
        , newest = fmap snd <$> held
        }
 where
  keep (new, loaded) (old, _) = (keepGood new old, loaded)
  keepGood new old = case (new, old) of
    (Left _, Right _) → old
    (Right n, Right o) → Right (merge n o)
    _ → new
  startLoading shown deliver = do
    wake ← newTMVarIO ()
    thread ← async $ forever do
      delay ← traverse (registerDelay . (* 1_000_000)) seconds
      atomically (maybe empty (readTVar >=> check) delay <|> takeTMVar wake)
      atomically (readTVar shown >>= check . (== Visible))
      loaded ← attempt load
      deliver (loaded, loaded)
    link thread
    pure wake
