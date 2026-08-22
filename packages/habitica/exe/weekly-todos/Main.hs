module Main (main) where

import Bluefin.Eff (runEff)
import Data.Aeson (defaultOptions, eitherDecodeFileStrict')
import Data.Aeson.TH (deriveFromJSON)
import Habitica
  ( Credentials (..)
  , GroupId
  , NewTodo (..)
  , Task (..)
  , UserId
  , assignTask
  , createGroupTodo
  , runHabitica
  )
import Habitica.Json (OrEmpty, orEmpty)
import Habitica.Systemd (loadCredential)
import Relude
import System.Environment qualified as Environment
import System.Exit qualified as Exit

data Config = MkConfig
  { userId ∷ UserId
  -- ^ The account the todos are created as; must manage the group.
  , groupId ∷ GroupId
  -- ^ The group the todos are created in.
  , weeklyTodos ∷ [TodoSpec]
  -- ^ Created in order, once per run.
  }

-- | A todo to create, as configured in the private repository.
data TodoSpec = MkTodoSpec
  { text ∷ Text
  -- ^ Title of the todo.
  , notes ∷ Maybe Text
  -- ^ Description shown below the title.
  , priority ∷ Maybe Double
  -- ^ Difficulty, one of 0.1, 1, 1.5 or 2.
  , assignees ∷ OrEmpty [UserId]
  -- ^ Users the todo is assigned to; empty means it stays unassigned.
  }

$(deriveFromJSON defaultOptions ''TodoSpec)

$(deriveFromJSON defaultOptions ''Config)

-- | Errors propagate, so systemd sees a failed unit instead of a silent no-op.
main ∷ IO ()
main = do
  config ← loadConfig
  apiToken ← loadCredential "habitica_token"
  runEff \io →
    runHabitica io MkCredentials{userId = config.userId, apiToken} \habitica →
      for_ config.weeklyTodos \todo → do
        task ← createGroupTodo habitica config.groupId (toNewTodo todo)
        let assignees = orEmpty todo.assignees
        unless (null assignees) $ void $ assignTask habitica task.taskId assignees

loadConfig ∷ IO Config
loadConfig =
  Environment.getArgs >>= \case
    [path] → eitherDecodeFileStrict' path >>= either (Exit.die . ("unusable config: " <>)) pure
    _ → Exit.die "usage: habitica-weekly-todos CONFIG_FILE"

toNewTodo ∷ TodoSpec → NewTodo
toNewTodo todo = MkNewTodo{text = todo.text, notes = todo.notes, priority = todo.priority, date = Nothing}
