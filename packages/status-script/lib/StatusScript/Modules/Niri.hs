module StatusScript.Modules.Niri (niriWorkspaces, niriEventStream) where

import Data.Aeson (ToJSON)
import Data.List.Extra (groupOn)
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import GHC.Generics (Generically (..))
import Niri (NiriState, Workspace (..), initialNiriState, updateNiriState)
import Niri qualified
import Optics
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude hiding (mapMaybe)
import StatusScript.CommandUtil (retryIndefinite)
import StatusScript.Env (Env (..))

-- Stream Niri IPC events
niriEventStream :: MonadHeadlessApp t m => Env -> m (Event t Niri.Event)
niriEventStream env = do
  (event, triggerEvent) <- newTriggerEvent
  liftIO $ env.fork "Niri IPC event stream" $ forever $ retryIndefinite 2 $ Niri.niriEvents triggerEvent
  pure event

data Monitor = MkMonitor
  { name :: Text
  , workspaces :: Seq SimpleWorkspace
  }
  deriving stock (Show, Generic)
  deriving ToJSON via Generically Monitor

data SimpleWorkspace = MkWorkspace
  { windows :: Int
  , focused :: Bool
  , active :: Bool
  , urgent :: Bool
  }
  deriving stock (Show, Generic)
  deriving ToJSON via Generically SimpleWorkspace

-- Returns a dynamic containing a map of monitors to their workspaces
niriWorkspaces
  :: MonadHeadlessApp t m
  => Env
  -> m (Dynamic t (Seq Monitor))
niriWorkspaces env = do
  events <- niriEventStream env
  fmap extractInfo <$> foldDyn updateNiriState initialNiriState events
 where
  extractInfo :: NiriState -> Seq Monitor
  extractInfo niriState =
    niriState.workspaces
      & groupOn (.output)
      & mapMaybe toOutputWorkspaces
      & Map.fromListWith (<>)
      & fmap (Seq.filter (\ws -> ws.windows > 0 || ws.focused || ws.active) . fmap simplify . Seq.sortOn (.idx))
      & Map.toList
      & fmap (\(output, ws) -> MkMonitor{name = output, workspaces = ws})
      & Seq.fromList
   where
    toOutputWorkspaces :: [Workspace] -> Maybe (Text, Seq Workspace)
    toOutputWorkspaces ws = (,fromList ws) <$> headOf (folded % #output % #_Just) ws

    simplify :: Niri.Workspace -> SimpleWorkspace
    simplify ws =
      MkWorkspace
        { windows = length $ filter (\win -> win.workspaceId == Just ws.id) niriState.windows
        , focused = ws.isFocused
        , active = ws.isActive
        , urgent = ws.isUrgent
        }
