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

data NiriWorkspace = NiriMkWorkspace
  { id :: Int
  , idx :: Int
  , output :: Maybe Text
  , is_focused :: Bool
  , is_active :: Bool
  }
  deriving Show

data NiriWindow = NiriMkWindow
  { title :: Maybe Text
  , app_id :: Maybe Text
  , is_focused :: Bool
  , is_floating :: Bool
  , is_urgent :: Bool
  }
  deriving Show

-- Convert new IPC workspace to legacy format
convertWorkspace :: Niri.Workspace -> NiriWorkspace
convertWorkspace ws =
  NiriMkWorkspace
    { id = fromIntegral ws.workspaceId
    , idx = fromIntegral ws.workspaceIdx
    , output = ws.workspaceOutput
    , is_focused = ws.workspaceIsFocused
    , is_active = ws.workspaceIsActive
    }

-- Convert new IPC window to legacy format
convertWindow :: Niri.Window -> NiriWindow
convertWindow win =
  NiriMkWindow
    { title = win.windowTitle
    , app_id = win.appId
    , is_focused = win.windowIsFocused
    , is_floating = win.windowIsFloating
    , is_urgent = win.windowIsUrgent
    }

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
  extractWorkspaces (Niri.WorkspacesChanged workspaces) =
    Just $ fromList [MkMonitor "default" (fromList $ map convertToWorkspace workspaces)]
  extractWorkspaces _ = Nothing

  convertToWorkspace :: Niri.Workspace -> Workspace
  convertToWorkspace ws =
    MkWorkspace
      { windows = 0 -- Would need window information to calculate this
      , focused = ws.workspaceIsFocused
      }
