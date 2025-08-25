module StatusScript.ReflexUtil
  ( performEventThreaded
  , concatEvents
  , processLines
  , tickEvent
  , taggedAndUpdated
  , updatedAndStart
  , performDynThreaded
  , flexiblePoll
  )
where

import Control.Concurrent (threadDelay)
import Control.Concurrent qualified as Conc
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import Say (sayErr)
import Shh ((|>))
import Shh qualified
import StatusScript.Env (Env (..))

-- Period in seconds.
tickEvent :: MonadHeadlessApp t m => Int -> m (Event t ())
tickEvent wait_time =
  tickLossyFromPostBuildTime (realToFrac wait_time)
    <&> void

-- | Int is microseconds to wait before polling again.
flexiblePoll :: MonadHeadlessApp t m => Env -> IO (a, Int) -> m (Event t a)
flexiblePoll env act = do
  pb <- getPostBuild
  rec ev_res <- performEventThreaded env (leftmost [ev_timeout, pb]) (const act)
      ev_timeout <- performEventThreaded env (snd <$> ev_res) threadDelay
  pure $ fst <$> ev_res

taggedAndUpdated :: Reflex t => Dynamic t a -> Event t b -> Event t a
taggedAndUpdated = \dynamic event -> leftmost [updated dynamic, tag (current dynamic) event]

updatedAndStart :: MonadHeadlessApp t m => Dynamic t a -> m (Event t a)
updatedAndStart the_dyn = getPostBuild <&> taggedAndUpdated the_dyn

oneSecond :: Int
oneSecond = 1000000

concatEvents :: (MonadHeadlessApp t m, Monoid b, Eq b) => [Event t b] -> m (Event t b)
concatEvents =
  mapM (holdDyn mempty)
    >>> fmap mconcat
    >=> holdUniqDyn
    >>> fmap updated

processLines :: forall t m. MonadHeadlessApp t m => Env -> Shh.Proc () -> m (Event t ByteString)
processLines = \env command -> do
  (event, trigger) <- newTriggerEvent
  liftIO $ env.fork "Processing lines" $ forever do
    Conc.threadDelay oneSecond
    Shh.ignoreFailure (command |> Shh.readInputLines (mapM_ (trigger . toStrict)))
    sayErr "A processLines command failed and will be restarted in a second."
  pure event

performDynThreaded :: MonadHeadlessApp t m => Env -> Dynamic t a -> b -> (a -> IO b) -> m (Dynamic t b)
performDynThreaded = \env dyn_in def' act -> do
  pb <- getPostBuild
  let trigger_event = leftmost [updated dyn_in, current dyn_in <@ pb]
  ev <- performEventThreaded env trigger_event $ \x -> liftIO $ act x
  holdDyn def' ev

-- Call IO action in a separate thread. If multiple events fire never run two actions in parallel and if more than one action queues up, only run the latest.
performEventThreaded :: MonadHeadlessApp t m => Env -> Event t a -> (a -> IO b) -> m (Event t b)
performEventThreaded env event action = do
  runnerState <- liftIO newEmptyTMVarIO
  (out_event, callback) <- newTriggerEvent
  performEvent_ $ event <&> liftIO . atomically . putTMVar runnerState
  liftIO $ env.fork "event performing control thread" $ forever do
    input <- atomically $ do
      takeTMVar runnerState
    action input >>= callback
  pure out_event
