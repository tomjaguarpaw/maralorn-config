module StatusScript.Modules.Agents (AgentState (..), AgentStatus, AgentSession (..), agentStatuses, agentSessions, agentOverview) where

import Control.Exception qualified as Exception
import Data.Aeson (FromJSON (..), ToJSON)
import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Generics (Generically (..))
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import StatusScript.Env (Env (..))
import StatusScript.FileWatch (watchDir)
import StatusScript.ReflexUtil (performEventThreaded, taggedAndUpdated, tickEvent)
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.FilePath (takeExtension, (</>))

data AgentState
  = Waiting
  | Busy
  | Background
  | Idle
  deriving stock (Show, Generic, Eq, Ord)
  deriving ToJSON via Generically AgentState

instance FromJSON AgentState where
  parseJSON = Aeson.withText "AgentState" \case
    "waiting" → pure Waiting
    "busy" → pure Busy
    "background" → pure Background
    "idle" → pure Idle
    other → fail ("unknown agent state " <> toString other)

data AgentStatus = MkAgentStatus
  { kittyPid ∷ Int32
  , cwd ∷ Text
  , state ∷ AgentState
  , since ∷ Int
  , started ∷ Maybe Int
  , prompt ∷ Maybe Text
  , name ∷ Maybe Text
  , contextPercent ∷ Maybe Double
  , contextTokens ∷ Maybe Int
  }
  deriving stock (Generic, Eq)
  deriving FromJSON via Generically AgentStatus

-- | One Claude Code session as listed in the overlay.
data AgentSession = MkAgentSession
  { name ∷ Text
  , dir ∷ Text
  , state ∷ AgentState
  , age ∷ Text
  , inState ∷ Text
  , context ∷ Text
  }
  deriving stock (Show, Generic, Eq)
  deriving ToJSON via Generically AgentSession

-- | Every session the Claude Code hook keeps a file for in ~/.claude/agent-status.
agentStatuses ∷ MonadHeadlessApp t m ⇒ Env → m (Dynamic t [AgentStatus])
agentStatuses env = do
  let dir = env.homeDir </> ".claude" </> "agent-status"
  liftIO $ createDirectoryIfMissing True dir
  pb ← getPostBuild
  changed ← watchDir env dir False (const True)
  trigger ← throttle 0.2 (leftmost [pb, void changed])
  holdUniqDyn =<< holdDyn [] =<< performEventThreaded env trigger \() → readAgentStatuses dir

readAgentStatuses ∷ FilePath → IO [AgentStatus]
readAgentStatuses dir = do
  files ← filter ((== ".json") . takeExtension) <$> listDirectory dir
  contents ← forM files \file → Exception.try @Exception.IOException (readFileBS (dir </> file))
  pure [status | Right bytes ← contents, Just status ← [Aeson.decodeStrict @AgentStatus bytes]]

-- | Sessions whose terminal is a current niri window, most urgent state first.
agentOverview
  ∷ MonadHeadlessApp t m
  ⇒ Env
  → Dynamic t [AgentStatus]
  → Dynamic t (Set Int32)
  → m (Dynamic t [AgentSession])
agentOverview env statuses windowPids = do
  pb ← getPostBuild
  tick ← tickEvent 60
  rows ←
    performEvent $
      taggedAndUpdated (zipDyn statuses windowPids) (leftmost [pb, tick]) <&> \(sts, pids) → do
        time ← liftIO getPOSIXTime
        pure $ toSessions env.homeDir (floor time) pids sts
  holdUniqDyn =<< holdDyn [] rows

toSessions ∷ FilePath → Int → Set Int32 → [AgentStatus] → [AgentSession]
toSessions home currentTime pids statuses =
  [ toSession home currentTime status
  | status ← sortOn (\s → (s.state, s.since)) statuses
  , Set.member status.kittyPid pids
  ]

-- | Sessions per kitty pid, newest state change first, durations refreshed every minute.
agentSessions ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t [AgentStatus] → m (Dynamic t (Map Int32 [AgentSession]))
agentSessions env statuses = do
  pb ← getPostBuild
  tick ← tickEvent 60
  sessions ←
    performEvent $
      taggedAndUpdated statuses (leftmost [pb, tick]) <&> \sts → do
        time ← liftIO getPOSIXTime
        pure $ sessionsByPid env.homeDir (floor time) sts
  holdUniqDyn =<< holdDyn mempty sessions

sessionsByPid ∷ FilePath → Int → [AgentStatus] → Map Int32 [AgentSession]
sessionsByPid home currentTime statuses =
  Map.fromListWith
    (flip (<>))
    [(status.kittyPid, [toSession home currentTime status]) | status ← sortOn (Down . (.since)) statuses]

toSession ∷ FilePath → Int → AgentStatus → AgentSession
toSession home currentTime status =
  MkAgentSession
    { name = fromMaybe "" (find (not . Text.null) (Text.strip <$> catMaybes [status.name, status.prompt]))
    , dir = homeRelative status.cwd
    , state = status.state
    , age = duration (fromMaybe status.since status.started)
    , inState = duration status.since
    , context = maybe "" (contextText status.contextTokens) status.contextPercent
    }
 where
  duration from = formatDuration (max 0 (currentTime - from))
  homeRelative cwd
    | cwd == toText home = "~"
    | Just rest ← Text.stripPrefix (toText home <> "/") cwd = "~/" <> rest
    | otherwise = cwd
  contextText tokens percent =
    show (round percent ∷ Int) <> "%" <> maybe "" (\t → " (" <> tokensText t <> ")") tokens
  tokensText t
    | t < 1000 = show t
    | otherwise = show (t `div` 1000) <> "k"

formatDuration ∷ Int → Text
formatDuration seconds
  | days > 0 = show days <> "d" <> show hours <> "h"
  | hours > 0 = show hours <> "h" <> show minutes <> "m"
  | otherwise = show minutes <> "m"
 where
  days = seconds `div` 86400
  hours = seconds `mod` 86400 `div` 3600
  minutes = seconds `mod` 3600 `div` 60
