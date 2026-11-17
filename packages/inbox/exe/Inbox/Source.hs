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

-- | Data loaded in the background, again every few seconds and whenever 'reload' asks.
data Source t a = MkSource
  { latest ∷ Dynamic t (Loaded a)
  -- ^ A failed load replaces only a failure, so data once loaded stays until a later load succeeds.
  , reload ∷ IO ()
  -- ^ Load again now instead of at the next poll; asks during a load lead to one more load.
  }

-- | Load in the background every given number of seconds. An exception that 'attempt' does not
--   describe ends the program.
source ∷ Reflex t ⇒ IOE e → Int → IO a → Dialog e t () (Source t a)
source io seconds = sourceWith io seconds const

-- | Like 'source', combining a successful load with the data held, e.g. to keep the good parts of
--   the last load.
sourceWith ∷ Reflex t ⇒ IOE e → Int → (a → a → a) → IO a → Dialog e t () (Source t a)
sourceWith io seconds merge load = proc () → do
  loader ← effectIOLoader io keepGood pure ⤙ ()
  wake ← effectIO io startPolling ⤙ loader
  returnA ⤙ MkSource{latest = loader.latest, reload = void (atomically (tryPutTMVar wake ()))}
 where
  keepGood new old = case (new, old) of
    (Left _, Right _) → old
    (Right n, Right o) → Right (merge n o)
    _ → new
  startPolling loader = do
    wake ← newEmptyTMVarIO
    thread ← async $ forever do
      loaded ← attempt load
      void (atomically =<< loader.reload loaded)
      delay ← registerDelay (seconds * 1_000_000)
      atomically ((readTVar delay >>= check) <|> takeTMVar wake)
    link thread
    pure wake
