module StatusScript.Modules.Niri (niriWorkspaces) where

import Data.Aeson (ToJSON)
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
import StatusScript.Warnings (BarDisplay (..), Warning (..))

-- Stream Niri IPC events
niriEventStream :: MonadHeadlessApp t m => Env -> m (Event t Niri.Event)
niriEventStream env = do
  (event, triggerEvent) <- newTriggerEvent
  liftIO $ env.fork "Niri IPC event stream" $ forever $ retryIndefinite 2 $ Niri.niriEvents triggerEvent
  pure event

data Monitor = MkMonitor
  { icon :: Char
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
  -> m (Dynamic t (Seq Monitor, [Warning]))
niriWorkspaces env = do
  events <- niriEventStream env
  fmap (extractInfo &&& extractLayoutWarning) <$> foldDyn updateNiriState initialNiriState events

extractLayoutWarning :: NiriState -> [Warning]
extractLayoutWarning niriState =
  [ MkWarning
    { description = []
    , heading = "Current keyboard layout"
    , barDisplay = Text layout
    , group = toEnum 0xf0313 -- nf-md-keyboard_variant
    , subgroup = Nothing
    }
  | niriState.keyboardLayouts.currentIdx /= 0
  , layout <- niriState.keyboardLayouts.names ^.. ix (fromEnum niriState.keyboardLayouts.currentIdx)
  ]

extractInfo :: NiriState -> Seq Monitor
extractInfo niriState =
  niriState.workspaces
    & mapMaybe toOutputWorkspaces
    & Map.fromListWith (<>)
    & fmap (Seq.filter (\ws -> ws.windows > 0 || ws.focused || ws.active) . fmap simplify . Seq.sortOn (.idx))
    & Map.toList
    & fmap (\(output, ws) -> MkMonitor{icon = outputIcon output, workspaces = ws})
    & Seq.fromList
 where
  simplify :: Niri.Workspace -> SimpleWorkspace
  simplify ws =
    MkWorkspace
      { windows = lengthOf (folded % filtered (\win -> win.workspaceId == Just ws.id)) niriState.windows
      , focused = ws.isFocused
      , active = ws.isActive
      , urgent = ws.isUrgent
      }

outputIcon :: Text -> Char
outputIcon = \case
  "eDP-1" -> toEnum 0xf0322 -- nf-md-laptop
  _ -> toEnum 0xf0379 -- nf-md-monitor

toOutputWorkspaces :: Workspace -> Maybe (Text, Seq Workspace)
toOutputWorkspaces ws = (,Seq.singleton ws) <$> ws.output
