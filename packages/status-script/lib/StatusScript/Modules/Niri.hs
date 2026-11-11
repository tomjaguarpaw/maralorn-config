module StatusScript.Modules.Niri (niriWorkspaces) where

import Data.Aeson (ToJSON)
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import GHC.Generics (Generically (..))
import Niri (NiriState, Window (..), Workspace (..), initialNiriState, updateNiriState)
import Niri qualified
import Optics
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude hiding (mapMaybe)
import StatusScript.AppIcon (appIcons)
import StatusScript.CommandUtil (retryIndefinite)
import StatusScript.Env (Env (..))
import StatusScript.Modules.Agents (AgentSession (..), AgentState)
import StatusScript.Warnings (BarDisplay (..), Warning (..))

-- Stream Niri IPC events
niriEventStream ∷ MonadHeadlessApp t m ⇒ Env → m (Event t Niri.Event)
niriEventStream env = do
  (event, triggerEvent) ← newTriggerEvent
  liftIO $ env.fork "Niri IPC event stream" $ forever $ retryIndefinite 2 $ Niri.niriEvents triggerEvent
  pure event

data Monitor = MkMonitor
  { icon ∷ Char
  , workspaces ∷ Seq SimpleWorkspace
  }
  deriving stock (Show, Generic)
  deriving ToJSON via Generically Monitor

data SimpleWorkspace = MkSimpleWorkspace
  { columns ∷ Seq (Seq MinimapWindow)
  , floatingWindows ∷ Seq MinimapWindow
  }
  deriving stock (Show, Generic)
  deriving ToJSON via Generically SimpleWorkspace

data WindowState
  = Focused
  | Urgent
  | Normal
  deriving stock (Show, Generic, Eq, Ord)
  deriving ToJSON via Generically WindowState

data MinimapWindow = MkMinimapWindow
  { state ∷ WindowState
  , agent ∷ Maybe AgentState
  , agents ∷ [AgentSession]
  , title ∷ Maybe Text
  , appId ∷ Maybe Text
  , icon ∷ Maybe FilePath
  }
  deriving stock (Show, Generic)
  deriving ToJSON via Generically MinimapWindow

-- Returns a dynamic containing a map of monitors to their workspaces
niriWorkspaces
  ∷ MonadHeadlessApp t m
  ⇒ Env
  → Dynamic t (Map Int32 [AgentSession])
  → m (Dynamic t (Seq Monitor, [Warning]), Dynamic t (Set Int32))
niriWorkspaces env agents = do
  events ← niriEventStream env
  niriState ← foldDyn updateNiriState initialNiriState events
  pids ← holdUniqDyn (windowPids <$> niriState)
  icons ← appIcons env =<< holdUniqDyn (windowAppIds <$> niriState)
  pure
    ( (\agentMap iconMap st → (extractInfo agentMap iconMap st, extractLayoutWarning st)) <$> agents <*> icons <*> niriState
    , pids
    )

windowPids ∷ NiriState → Set Int32
windowPids niriState = Set.fromList (mapMaybe (.pid) (Map.elems niriState.windows))

windowAppIds ∷ NiriState → Set Text
windowAppIds niriState = Set.fromList (mapMaybe (.appId) (Map.elems niriState.windows))

extractLayoutWarning ∷ NiriState → [Warning]
extractLayoutWarning niriState =
  [ MkWarning
      { description = []
      , heading = "Current keyboard layout"
      , barDisplay = Text layout
      , group = toEnum 0xf0313 -- nf-md-keyboard_variant
      , subgroup = Nothing
      }
  | niriState.keyboardLayouts.currentIdx /= 0
  , layout ← niriState.keyboardLayouts.names ^.. ix (fromEnum niriState.keyboardLayouts.currentIdx)
  ]

extractInfo ∷ Map Int32 [AgentSession] → Map Text FilePath → NiriState → Seq Monitor
extractInfo agents icons niriState =
  niriState.workspaces
    & Map.elems
    & mapMaybe toOutputWorkspaces
    & Map.fromListWith (<>)
    & fmap (mapMaybe shouldShowWorkspace . Seq.sortOn (.idx))
    & Map.toList
    & fmap (\(output, ws) → MkMonitor{icon = outputIcon output, workspaces = ws})
    & Seq.fromList
 where
  shouldShowWorkspace ∷ Niri.Workspace → Maybe SimpleWorkspace
  shouldShowWorkspace ws
    | not (null columns && null floatingWindows) || ws.isFocused || ws.isActive =
        Just MkSimpleWorkspace{columns = columns, floatingWindows = floatingWindows}
    | otherwise = Nothing
   where
    columns =
      tiledWindows
        & fmap swap
        & Map.fromList
        & nestMap
        & fmap (mapElemsSeq . fmap (toMinimapWindow agents icons))
        & mapElemsSeq
    floatingWindows = Seq.fromList $ toMinimapWindow agents icons <$> floatingWindowsList
    (floatingWindowsList, tiledWindows) =
      niriState.windows
        & Map.filter (\win → win.workspaceId == Just ws.id)
        & fmap (\win → maybe (Left win) (Right . (win,)) win.layout.posInScrollingLayout)
        & Map.elems
        & partitionEithers

-- Helper functions
mapElemsSeq ∷ Map.Map k v → Seq v
mapElemsSeq = Seq.fromList . Map.elems

nestMap ∷ (Ord k1, Ord k2) ⇒ Map.Map (k1, k2) v → Map.Map k1 (Map.Map k2 v)
nestMap = Map.fromListWith Map.union . fmap (\((k1, k2), v) → (k1, Map.singleton k2 v)) . Map.toList

toMinimapWindow ∷ Map Int32 [AgentSession] → Map Text FilePath → Window → MinimapWindow
toMinimapWindow agents icons win =
  MkMinimapWindow
    { state = windowState
    , agent = (.state) <$> viaNonEmpty head sessions
    , agents = sessions
    , title = win.title
    , appId = win.appId
    , icon = win.appId >>= (`Map.lookup` icons)
    }
 where
  sessions = fromMaybe [] (win.pid >>= (`Map.lookup` agents))
  windowState
    | win.isFocused = Focused
    | win.isUrgent = Urgent
    | otherwise = Normal

outputIcon ∷ Text → Char
outputIcon = \case
  "eDP-1" → toEnum 0xf0322 -- nf-md-laptop
  _ → toEnum 0xf0379 -- nf-md-monitor

toOutputWorkspaces ∷ Workspace → Maybe (Text, Seq Workspace)
toOutputWorkspaces ws = (,Seq.singleton ws) <$> ws.output
