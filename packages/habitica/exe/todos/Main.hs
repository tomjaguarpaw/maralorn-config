module Main (main) where

import Bluefin.Eff (Eff, runEff, type (:>))
import Data.Aeson (defaultOptions, eitherDecodeFileStrict')
import Data.Aeson.TH (deriveFromJSON)
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time (Day, addDays, getZonedTime, localDay, zonedTimeToLocalTime)
import Habitica
  ( Credentials (..)
  , GroupId
  , Habitica
  , NewTodo (..)
  , Task (..)
  , UserId
  , assignTask
  , createGroupTodo
  , groupTodos
  , runHabitica
  )
import Habitica.Json (OrEmpty, orEmpty)
import Habitica.Matrix qualified as Matrix
import Habitica.Schedule (Schedule, isToCreate, periodName, rotationSlot)
import Habitica.Systemd (loadCredential)
import Relude
import System.Environment qualified as Environment
import System.Exit qualified as Exit

data Config = MkConfig
  { userId ∷ UserId
  -- ^ The account the todos are created as; must manage the group.
  , groupId ∷ GroupId
  -- ^ The group the todos are created in.
  , server ∷ Text
  -- ^ Base URL of the Matrix homeserver the notices go to.
  , room ∷ Text
  -- ^ Internal id of the room the notices go to.
  , userNames ∷ OrEmpty (Map UserId Text)
  -- ^ Display names for Habitica users, since the config only carries ids.
  , todos ∷ [TodoSpec]
  -- ^ Checked once per run; those whose creation day is today get created.
  }

-- | A recurring todo, as configured in the private repository.
data TodoSpec = MkTodoSpec
  { text ∷ Text
  -- ^ Title of the todo, and what identifies it among the group’s open todos.
  , notes ∷ Maybe Text
  -- ^ Description shown below the title.
  , priority ∷ Maybe Double
  -- ^ Difficulty, one of 0.1, 1, 1.5 or 2.
  , schedule ∷ Schedule
  -- ^ How often the todo is created, and on which day.
  , deadlineDays ∷ Maybe Integer
  -- ^ Days from the creation day to the due date; no due date when absent.
  , rotation ∷ OrEmpty [[Text]]
  -- ^ Assignees by their 'userNames' name, one slot per turn; empty leaves the
  --   todo unassigned.
  }

-- | A todo to create today, with the turn already worked out.
data Planned = MkPlanned
  { spec ∷ TodoSpec
  -- ^ The todo as configured.
  , assignees ∷ [UserId]
  -- ^ Whose turn it is, resolved to the ids the API wants.
  , assigneeNames ∷ [Text]
  -- ^ The same users under their configured names, for the notice.
  }

$(deriveFromJSON defaultOptions ''TodoSpec)

$(deriveFromJSON defaultOptions ''Config)

-- | Errors propagate, so systemd sees a failed unit instead of a silent no-op.
-- The todos are created before any notice goes out, so an unreachable homeserver
-- costs notifications rather than todos.
main ∷ IO ()
main = do
  config ← loadConfig
  users ← orDie (userIndex config)
  today ← localDay . zonedTimeToLocalTime <$> getZonedTime
  let (toCreate, later) = partition (isToCreate today . (.schedule)) config.todos
  traverse_ (\problem → putTextLn [i|Warning: #{problem}|]) (unknownNames users later)
  case toCreate of
    [] → putTextLn [i|Nothing to create on #{show today ∷ Text}.|]
    _ → do
      -- Every name is resolved before the first todo is created, so a typo
      -- cannot leave half the todos created and the rest missing.
      planned ← orDie (traverse (plan users today) toCreate)
      apiToken ← loadCredential "habitica_token"
      session ← Matrix.openSession config.server =<< loadCredential "matrix_token"
      notices ← runEff \io →
        runHabitica io MkCredentials{userId = config.userId, apiToken} \habitica → do
          open ← groupTodos habitica config.groupId
          snd <$> foldlM (create habitica config today) ((.text) <$> open, []) planned
      traverse_ (Matrix.sendMessage session config.room) notices

orDie ∷ Either Text a → IO a
orDie = either (Exit.die . toString) pure

loadConfig ∷ IO Config
loadConfig =
  Environment.getArgs >>= \case
    [path] → eitherDecodeFileStrict' path >>= either (Exit.die . ("unusable config: " <>)) pure
    _ → Exit.die "usage: habitica-todos CONFIG_FILE"

-- | Habitica ids by the name their user is configured under, i.e. 'userNames'
-- the other way round. One name standing for several ids would make a rotation
-- ambiguous, so it is rejected rather than resolved arbitrarily.
userIndex ∷ Config → Either Text (Map Text UserId)
userIndex config
  | null ambiguous = Right (Map.mapMaybe listToMaybe byName)
  | otherwise = Left [i|userNames gives one name to several ids: #{shown}|]
 where
  byName = Map.fromListWith (<>) [(name, [user]) | (user, name) ← Map.toList (orEmpty config.userNames)]
  ambiguous = Map.keys (Map.filter ((> 1) . length) byName)
  shown = Text.intercalate ", " ambiguous

-- | Every rotation name that 'userNames' does not list, with the todo it appears
-- in. Reported for the todos that are not to be created today, so that a typo
-- shows up in the log now rather than on the todo's next creation day, which for a
-- monthly todo can be weeks away. For the todos that /are/ to be created today the
-- same problem is fatal instead, see 'plan'.
unknownNames ∷ Map Text UserId → [TodoSpec] → [Text]
unknownNames users todos =
  [ unknownName spec.text name
  | spec ← todos
  , name ← join (orEmpty spec.rotation)
  , not (Map.member name users)
  ]

unknownName ∷ Text → Text → Text
unknownName title name = [i|rotation of “#{title}” names “#{name}”, which userNames does not list|]

-- | Work out whose turn a todo is, failing on a name 'userNames' does not list.
-- The API silently ignores an unknown assignee, which would leave a todo nobody
-- can complete, blocking the entry every period after that.
plan ∷ Map Text UserId → Day → TodoSpec → Either Text Planned
plan users today spec = do
  assignees ← traverse resolve names
  pure MkPlanned{spec, assignees, assigneeNames = names}
 where
  names = rotationSlot spec.schedule today (orEmpty spec.rotation)
  resolve name = maybe (Left (unknownName spec.text name)) Right (Map.lookup name users)

-- | Create one todo unless a todo of the same title is still open, collecting
-- the notice to post for it. Carries the titles that are taken, so that two specs
-- landing on the same day cannot both create the same todo.
create
  ∷ e :> es
  ⇒ Habitica e
  → Config
  → Day
  → ([Text], [Matrix.MessageText])
  → Planned
  → Eff es ([Text], [Matrix.MessageText])
create habitica config today (taken, notices) planned
  | title `elem` taken = pure (taken, notices <> [stillOpenNotice planned.spec])
  | otherwise = do
      task ← createGroupTodo habitica config.groupId (toNewTodo planned.spec deadline)
      unless (null planned.assignees) $ void $ assignTask habitica task.taskId planned.assignees
      pure (title : taken, notices <> [createdNotice planned deadline])
 where
  title = planned.spec.text
  deadline = flip addDays today <$> planned.spec.deadlineDays

toNewTodo ∷ TodoSpec → Maybe Day → NewTodo
toNewTodo spec date = MkNewTodo{text = spec.text, notes = spec.notes, priority = spec.priority, date}

-- | What to post about a todo that was just created.
createdNotice ∷ Planned → Maybe Day → Matrix.MessageText
createdNotice planned deadline =
  Matrix.escaped ("Neue Aufgabe " <> planned.spec.text) <> case catMaybes [assigneeNote, deadlineNote] of
    [] → mempty
    details → Matrix.literal " — " <> Matrix.intercalateMsgPlain " " details
 where
  assigneeNote =
    guard (not (null planned.assigneeNames))
      $> Matrix.escaped ("zugewiesen an " <> Text.intercalate ", " planned.assigneeNames)
  deadlineNote = deadline <&> \day → Matrix.literal [i|zu erledigen bis #{show day ∷ Text}|]

-- | What to post instead when the previous todo of the same title is still open.
stillOpenNotice ∷ TodoSpec → Matrix.MessageText
stillOpenNotice spec =
  Matrix.escaped spec.text <> Matrix.literal [i| ist noch offen — kein neues Todo #{period}.|]
 where
  period = periodName spec.schedule
