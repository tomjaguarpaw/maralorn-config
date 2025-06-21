module StatusScript.Modules.Niri (niriWorkspaces, niriEventStream) where

import Control.Monad.Extra (untilJustM)
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.String.Interpolate (i)
import Network.Socket qualified as Network
import Network.Socket.ByteString qualified as Network
import Niri qualified
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude hiding (mapMaybe)
import StatusScript.CommandUtil (loadSystemdEnv, retryIndefinite)
import StatusScript.Env (Env (..))
import System.Environment (getEnv)

-- Stream Niri IPC events
niriEventStream :: MonadHeadlessApp t m => Env -> m (Event t Niri.Event)
niriEventStream env = do
  (event, triggerEvent) <- newTriggerEvent
  liftIO $ env.fork "Niri IPC event stream" $ watchNiri triggerEvent
  pure event

watchNiri :: (Niri.Event -> IO ()) -> IO ()
watchNiri callback = forever $ retryIndefinite 2 watch
 where
  watch = do
    socket <- Network.socket Network.AF_UNIX Network.Stream Network.defaultProtocol
    loadSystemdEnv "NIRI_SOCKET"
    socket_name <- getEnv "NIRI_SOCKET"
    Network.connect socket (Network.SockAddrUnix socket_name)
    untilJustM $ do
      message <- Network.recv socket 4096
      if ByteString.null message
        then pure $ Just ()
        else do
          case Aeson.decode' (LazyByteString.fromStrict message) of
            Just event -> callback event >> pure Nothing
            Nothing -> pure Nothing -- Skip malformed messages

-- Legacy Event types for backward compatibility

data Monitor = MkMonitor
  { name :: Text
  , workspaces :: Seq Workspace
  }

data Workspace = MkWorkspace
  { windows :: Int
  , focused :: Bool
  }
  deriving Show

niriWorkspaces
  :: MonadHeadlessApp t m
  => Env
  -> m (Dynamic t (Seq Monitor))
niriWorkspaces env = do
  events <- niriEventStream env
  let workspaceEvents = mapMaybe extractWorkspaces events
  holdDyn mempty workspaceEvents
 where
  extractWorkspaces :: Niri.Event -> Maybe (Seq Monitor)
  extractWorkspaces = undefined
