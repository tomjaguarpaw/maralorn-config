{-# LANGUAGE Arrows #-}

module Inbox.Source (Source (..), source, sourceWith) where

import Bluefin.Dialog (Dialog, Loader (..), Visible (..), effect, effectIO, effectIOLoader)
import Bluefin.IO (IOE, effIO, effReader)
import Bluefin.Reflex (ReflexAction (MkReflexAction), performEffEvent, reflex, withReflex)
import Control.Arrow (returnA)
import Control.Concurrent.Async (async, link)
import Control.Concurrent.STM (check, registerDelay)
import Inbox (Loaded, attempt)
import Reflex (Dynamic, Event, Reflex, current, sample, updated)
import Relude

-- | Data loaded in the background whenever a reload is requested and, if polled, at the start and
--   every few seconds.
data Source t a = MkSource
  { latest ∷ Dynamic t (Loaded a)
  -- ^ A failed load replaces only a failure, so data once loaded stays until a later load succeeds.
  , newest ∷ Dynamic t (Loaded a)
  -- ^ What the most recent load gave, a failure included, not combined with the data held.
  }

-- | Load in the background every given number of seconds and at each request, but only while the
--   dialog is 'Visible': a load falling due meanwhile waits for it; requests during a load lead to
--   one more load. An exception that 'attempt' does not describe
--   ends the program.
source ∷ Reflex t ⇒ IOE e → Dynamic t Visible → Int → IO a → Dialog e t (Event t ()) (Source t a)
source io visible seconds = sourceWith io visible (Just seconds) const

-- | The visibility as it changes, for a thread to wait on.
mirror ∷ Reflex t ⇒ IOE e → Dynamic t Visible → Dialog e t () (TVar Visible)
mirror io visible = effect \() → MkReflexAction $ effReader \r → withReflex r do
  shown ← effIO io . newTVarIO =<< reflex r (sample (current visible))
  _ ← performEffEvent r (effIO io . atomically . writeTVar shown <$> updated visible)
  pure shown

-- | Wake the loading thread at each request.
requested ∷ Reflex t ⇒ IOE e → Dialog e t (Event t (), TMVar ()) ()
requested io = effect \(reloads, wake) → MkReflexAction $ effReader \r → withReflex r do
  void (performEffEvent r (effIO io (void (atomically (tryPutTMVar wake ()))) <$ reloads))

-- | Like 'source', combining a successful load with the data held, e.g. to keep the good parts of
--   the last load; with 'Nothing' instead of the seconds it loads only on request, the first time
--   included.
sourceWith
  ∷ Reflex t ⇒ IOE e → Dynamic t Visible → Maybe Int → (a → a → a) → IO a → Dialog e t (Event t ()) (Source t a)
sourceWith io visible seconds merge load = proc reloads → do
  loader ← effectIOLoader io keep (\loaded → pure (loaded, loaded)) ⤙ ()
  shown ← mirror io visible ⤙ ()
  wake ← effectIO io (uncurry startLoading) ⤙ (shown, loader)
  requested io ⤙ (reloads, wake)
  returnA
    ⤙
      MkSource
        { latest = fmap fst <$> loader.latest
        , newest = fmap snd <$> loader.latest
        }
 where
  keep (new, loaded) (old, _) = (keepGood new old, loaded)
  keepGood new old = case (new, old) of
    (Left _, Right _) → old
    (Right n, Right o) → Right (merge n o)
    _ → new
  startLoading shown loader = do
    wake ← if isJust seconds then newTMVarIO () else newEmptyTMVarIO
    thread ← async $ forever do
      delay ← traverse (registerDelay . (* 1_000_000)) seconds
      atomically (maybe empty (readTVar >=> check) delay <|> takeTMVar wake)
      atomically (readTVar shown >>= check . (== Visible))
      loaded ← attempt load
      void (atomically =<< loader.reload loaded)
    link thread
    pure wake
