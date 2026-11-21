{-# LANGUAGE Arrows #-}

module Inbox.Source (Source (..), source, sourceWith) where

import Bluefin.Dialog (Dialog, Loader (..), effectIO, effectIOLoader)
import Bluefin.IO (IOE)
import Control.Arrow (returnA)
import Control.Concurrent.Async (async, link)
import Control.Concurrent.STM (check, registerDelay)
import Inbox (Loaded, attempt)
import Reflex (Dynamic, Reflex)
import Relude

-- | Data loaded in the background whenever 'reload' asks and, if polled, at the start and every few
--   seconds.
data Source t a = MkSource
  { latest ∷ Dynamic t (Loaded a)
  -- ^ A failed load replaces only a failure, so data once loaded stays until a later load succeeds.
  , newest ∷ Dynamic t (Loaded a)
  -- ^ What the most recent load gave, a failure included, not combined with the data held.
  , reload ∷ IO ()
  -- ^ Load now, or once the condition holds; asks during a load lead to one more load.
  }

-- | Load in the background every given number of seconds, but only while the transaction gives
--   'True': a load falling due meanwhile waits for it. An exception that 'attempt' does not describe
--   ends the program.
source ∷ Reflex t ⇒ IOE e → STM Bool → Int → IO a → Dialog e t () (Source t a)
source io watched seconds = sourceWith io watched (Just seconds) const

-- | Like 'source', combining a successful load with the data held, e.g. to keep the good parts of
--   the last load; with 'Nothing' instead of the seconds it loads only when 'reload' asks, the
--   first time included.
sourceWith ∷ Reflex t ⇒ IOE e → STM Bool → Maybe Int → (a → a → a) → IO a → Dialog e t () (Source t a)
sourceWith io watched seconds merge load = proc () → do
  loader ← effectIOLoader io keep (\loaded → pure (loaded, loaded)) ⤙ ()
  wake ← effectIO io startLoading ⤙ loader
  returnA
    ⤙
      MkSource
        { latest = fmap fst <$> loader.latest
        , newest = fmap snd <$> loader.latest
        , reload = void (atomically (tryPutTMVar wake ()))
        }
 where
  keep (new, loaded) (old, _) = (keepGood new old, loaded)
  keepGood new old = case (new, old) of
    (Left _, Right _) → old
    (Right n, Right o) → Right (merge n o)
    _ → new
  startLoading loader = do
    wake ← if isJust seconds then newTMVarIO () else newEmptyTMVarIO
    thread ← async $ forever do
      delay ← traverse (registerDelay . (* 1_000_000)) seconds
      atomically (maybe empty (readTVar >=> check) delay <|> takeTMVar wake)
      atomically (check =<< watched)
      loaded ← attempt load
      void (atomically =<< loader.reload loaded)
    link thread
    pure wake
