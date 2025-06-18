module StatusScript.Modules.Niri (niriWorkspaces) where

import Control.Monad.Extra (untilJustM)
import Data.ByteString qualified as ByteString
import Data.String.Interpolate (i)
import Network.Socket qualified as Network
import Network.Socket.ByteString qualified as Network
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import StatusScript.CommandUtil (loadSystemdEnv, retryIndefinite)
import StatusScript.Env (Env)
import System.Environment (getEnv)

watchHyprland :: IO () -> IO Void
watchHyprland cb = forever $ retryIndefinite 2 watch
 where
  watch = do
    socket <- Network.socket Network.AF_UNIX Network.Stream Network.defaultProtocol
    loadSystemdEnv "NIRI_SOCKET"
    socket_name <- getEnv "NIRI_SOCKET"
    Network.connect socket (Network.SockAddrUnix socket_name)
    untilJustM $
      Network.recv socket 1028 >>= \case
        x | ByteString.null x -> pure $ Just ()
        _ -> cb >> pure Nothing

data Event
  = WorkspacesChanged (Seq NiriWorkspace)
  | WorkspaceUrgencyChanged
  | WorkspaceActivated
  | WorkspaceActiveWindowChanged
  | WindowsChanged
  | WindowOpenedOrCHanged
  | WindowClosed
  | WindowFocusChanged
  | WindowUrgencyChanged
  | UnknownEvent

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

niriWorkspaces
  :: MonadHeadlessApp t m
  => Env
  -> m (Dynamic t (Seq Monitor))
niriWorkspaces env = undefined
