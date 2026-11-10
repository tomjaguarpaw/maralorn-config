module StatusScript.Modules.Agents (AgentState (..), agentStates) where

import Control.Exception qualified as Exception
import Data.Aeson (FromJSON (..), ToJSON)
import Data.Aeson qualified as Aeson
import Data.Map.Strict qualified as Map
import GHC.Generics (Generically (..))
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import StatusScript.Env (Env (..))
import StatusScript.FileWatch (watchDir)
import StatusScript.ReflexUtil (performEventThreaded)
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
  , state ∷ AgentState
  , since ∷ Int
  }
  deriving stock Generic
  deriving FromJSON via Generically AgentStatus

-- | Agent state per kitty pid, from the files the Claude Code hook keeps in ~/.claude/agent-status.
agentStates ∷ MonadHeadlessApp t m ⇒ Env → m (Dynamic t (Map Int32 AgentState))
agentStates env = do
  let dir = env.homeDir </> ".claude" </> "agent-status"
  liftIO $ createDirectoryIfMissing True dir
  pb ← getPostBuild
  changed ← watchDir env dir False (const True)
  trigger ← throttle 0.2 (leftmost [pb, void changed])
  holdUniqDyn =<< holdDyn mempty =<< performEventThreaded env trigger \() → readAgentStates dir

readAgentStates ∷ FilePath → IO (Map Int32 AgentState)
readAgentStates dir = do
  files ← filter ((== ".json") . takeExtension) <$> listDirectory dir
  contents ← forM files \file → Exception.try @Exception.IOException (readFileBS (dir </> file))
  let statuses = [status | Right bytes ← contents, Just status ← [Aeson.decodeStrict @AgentStatus bytes]]
  pure $ (.state) <$> Map.fromListWith newer [(status.kittyPid, status) | status ← statuses]
 where
  newer a b = if a.since >= b.since then a else b
