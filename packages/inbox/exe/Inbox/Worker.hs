module Inbox.Worker (Worker, withWorker, start, run) where

import Control.Concurrent.Async (link, withAsync)
import Control.Concurrent.STM (TQueue, newTQueueIO, readTQueue, writeTQueue)
import Relude

-- | Runs jobs one at a time on a thread of its own, in the order they were handed over.
newtype Worker = MkWorker
  { jobs ∷ TQueue (IO ())
  -- ^ Jobs not yet started.
  }

-- | A worker for as long as the continuation runs. A job that throws ends the program.
withWorker ∷ (Worker → IO a) → IO a
withWorker k = do
  jobs ← newTQueueIO
  withAsync (forever (join (atomically (readTQueue jobs)))) \thread → do
    link thread
    k MkWorker{jobs}

-- | Hand the job over; the transaction waits for its result.
start ∷ Worker → IO a → IO (STM a)
start worker job = do
  result ← newEmptyTMVarIO
  atomically (writeTQueue worker.jobs (job >>= atomically . putTMVar result))
  pure (readTMVar result)

-- | Run the job in its turn and wait for its result. Never from a job on the same worker: it
--   would wait for itself forever.
run ∷ Worker → IO a → IO a
run worker = start worker >=> atomically
