module Vikunja
  ( updateLoop
  , url
  , defaultOptions
  , defaultProject
  , fetchAll
  , Task (..)
  , defaultKanban
  , Query (..)
  , Bucket (..)
  , Project (..)
  , View (..)
  , maybeBucket
  , awaitingBucket
  , scheduleBucketNames
  , ensureBucket
  , ensureChange
  , changeTask
  , setStartDate
  , setTitle
  , markDone
  , deleteTask
  , NewTask (..)
  , createSubtask
  , createTask
  , mailTask
  , fetchOpenTasks
  , fetchTask
  , openParents
  , setParent
  , descendants
  , isCategory
  , Label (..)
  , inboxBucket
  , backlogBucket
  , doingBucket
  , todayBucket
  , tomorrowBucket
  , weekBucket
  , nextWeekBucket
  , fetchBoard
  , rollover
  , readContextLabels
  , ContextLabel (..)
  , ancestors
  , treeContext
  )
where

import Control.Concurrent (threadDelay)
import Control.Monad.Trans.State.Strict (modifyM)
import Data.Aeson
  ( FromJSON (..)
  , Result (..)
  , ToJSON (..)
  , Value (..)
  , eitherDecodeFileStrict'
  , encode
  , fromJSON
  , withText
  )
import Data.Aeson.Optics
import Data.List qualified as List
import Data.Map.Optics (toMapOf)
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time
import Network.Wreq hiding (get)
import Network.Wreq qualified as Wreq hiding (get)
import Optics
import Relude
import System.Directory (XdgDirectory (XdgConfig), doesFileExist, getXdgDirectory)
import System.Environment (getEnvironment)
import System.Process.Typed (proc, readProcessStdout_, setEnv)
import System.Which (staticWhich)

url ∷ Text
url = "https://todo.darmstadt.ccc.de/api/v1"

inboxLabel, parentLabel, categoryLabel, unsortedLabel ∷ Label
inboxLabel = Label 11
parentLabel = Label 12
categoryLabel = Label 15
unsortedLabel = Label 30

maybeBucket
  , awaitingBucket
  , inboxBucket
  , waitingBucket
  , projectBucket
  , backlogBucket
  , doingBucket
  , todayBucket
  , tomorrowBucket
  , weekBucket
  , nextWeekBucket
    ∷ Bucket
maybeBucket = 52
awaitingBucket = 53
inboxBucket = 55
waitingBucket = 56
projectBucket = 58
backlogBucket = 42
doingBucket = 50
todayBucket = 49
tomorrowBucket = 122
weekBucket = 48
nextWeekBucket = 123

-- | The kanban buckets a task can be scheduled into, labelled with their names in Vikunja.
scheduleBucketNames ∷ Seq (Text, Bucket)
scheduleBucketNames =
  fromList
    [ ("Doing", doingBucket)
    , ("Heute", todayBucket)
    , ("Morgen", tomorrowBucket)
    , ("Diese Woche", weekBucket)
    , ("Nächste Woche", nextWeekBucket)
    , ("Backlog", backlogBucket)
    ]

scheduleBuckets ∷ Set Bucket
scheduleBuckets = fromList (toList (snd <$> scheduleBucketNames))

wantColor, mustColor, shouldColor, urgentColor ∷ Text
wantColor = "1a5fb4"
mustColor = "ffbe6f"
shouldColor = ""
urgentColor = "ff0000"

getToken ∷ IO Text
getToken = Text.strip . decodeUtf8 <$> readFileBS "/run/agenix/vikunja-token"

newtype Label = Label
  { id ∷ Int
  }
  deriving anyclass FromJSON
  deriving stock (Generic, Show, Eq, Ord)

newtype Bucket = Bucket Int
  deriving newtype (Num, FromJSON, ToJSON, Show, Eq, Ord)

newtype View = View Int
  deriving newtype (Num, FromJSON, ToJSON, Show, Eq, Ord)

newtype Project = Project Int
  deriving newtype (Num, FromJSON, ToJSON, Show, Eq, Ord)

newtype Time = Time (Maybe ZonedTime)
  deriving newtype Show
  deriving stock Generic

instance Eq Time where
  Time (Just (ZonedTime a b)) == Time (Just (ZonedTime c d)) = a == c && b == d
  Time Nothing == Time Nothing = True
  _ == _ = False

timeFormatString ∷ String
timeFormatString = "%FT%T%Ez"

defaultTime ∷ String
defaultTime = "0001-01-01T00:00:00Z"

instance FromJSON Time where
  parseJSON =
    withText "Datetime" $
      fmap Time . \case
        "0001-01-01T00:00:00Z" → pure Nothing
        x → fmap Just . parseTimeM True defaultTimeLocale timeFormatString . toString $ x

instance ToJSON Time where
  toJSON =
    String . toText . \case
      Time Nothing → defaultTime
      Time (Just x) → formatTime defaultTimeLocale timeFormatString x

data Task = Task
  { id ∷ Int
  , done ∷ Bool
  , title ∷ Text
  , description ∷ Text
  , created ∷ Time
  , updated ∷ Time
  , start_date ∷ Time
  , due_date ∷ Time
  -- ^ 'Nothing' inside when the task has no due date.
  , repeat_after ∷ Int
  , repeat_mode ∷ Int
  , project_id ∷ Project
  , priority ∷ Int
  , bucket_id ∷ Bucket
  , labels ∷ Maybe (Set Label)
  , related_tasks ∷ RelatedTasks
  , position ∷ Double
  }
  deriving anyclass FromJSON
  deriving stock (Generic, Show, Eq)

data RelatedTasks = RelatedTasks
  { subtask ∷ Maybe (Set RelatedTask)
  , blocked ∷ Maybe (Set RelatedTask)
  , parenttask ∷ Maybe (Set RelatedTask)
  }
  deriving anyclass FromJSON
  deriving stock (Generic, Show, Eq, Ord)

data RelatedTask = RelatedTask
  { done ∷ Bool
  , id ∷ Int
  }
  deriving anyclass FromJSON
  deriving stock (Generic, Show, Eq, Ord)

data SetLabel = SetLabel
  { created ∷ Time
  , label_id ∷ Int
  }
  deriving anyclass ToJSON
  deriving stock (Generic, Show)

newtype SetBucket = SetBucket
  { task_id ∷ Int
  }
  deriving anyclass ToJSON
  deriving stock (Generic, Show)

-- | A task to create in the default project.
data NewTask = NewTask
  { title ∷ Text
  , description ∷ Text
  -- ^ HTML.
  }
  deriving anyclass ToJSON
  deriving stock (Generic, Show)

newtype CreatedTask = CreatedTask
  { id ∷ Int
  }
  deriving anyclass FromJSON
  deriving stock (Generic, Show)

data NewRelation = NewRelation
  { other_task_id ∷ Int
  , relation_kind ∷ Text
  }
  deriving anyclass ToJSON
  deriving stock (Generic, Show)

ensureLabel ∷ Options → Task → Label → Bool → IO Task
ensureLabel opts task label should_exist = do
  when (new_task /= task) $ do
    putTextLn [i|#{if should_exist then "setting" else "unsetting" :: Text} #{label} for #{task}|]
    void $
      if should_exist
        then Wreq.putWith opts [i|#{url}/tasks/#{task_id}/labels|] (encode $ SetLabel task.created label.id)
        else Wreq.deleteWith opts [i|#{url}/tasks/#{task_id}/labels/#{label_id}|]
  pure new_task
 where
  task_id = task.id
  label_id = label.id
  new_task = task & #labels % non mempty %~ (if should_exist then Set.insert else Set.delete) label

ensureBucket ∷ Options → Task → Project → View → Bucket → IO Task
ensureBucket opts task project view' bucket = do
  when (new_task /= task) $ do
    putTextLn [i|Setting bucket #{bucket} for #{task}|]
    void $
      Wreq.postWith opts [i|#{url}/projects/#{project}/views/#{view'}/buckets/#{bucket}/tasks|] (encode $ SetBucket task.id)
  pure new_task
 where
  new_task = task & #bucket_id .~ bucket

ensureUncheckedDescription ∷ UTCTime → Task → Value → Value
ensureUncheckedDescription now t
  | isPostponed now t =
      over
        (key "description" % _String)
        ( Text.replace "data-checked=\"true\"" "data-checked=\"false\""
            >>> Text.replace "checked=\"checked\"" ""
        )
  | otherwise = id

ensureRecentRepetition ∷ UTCTime → Task → Value → Value
ensureRecentRepetition now t
  | t.repeat_mode == 0
  , t.repeat_after > 0
  , t.repeat_after < 7
  , maybe
      False
      ((<= now) . addUTCTime oneDay . zonedTimeToUTC)
      (t.start_date ^? #_Time % _Just) =
      over (key "start_date" % _JSON % timeLocaltime) (addLocalTime oneDay)
  | otherwise = id

oneDay ∷ NominalDiffTime
oneDay = 86400

timeLocaltime ∷ AffineTraversal' Time LocalTime
timeLocaltime = #_Time % _Just % lens zonedTimeToLocalTime (\z l → z{zonedTimeToLocalTime = l})

ensureColor ∷ Text → Value → Value
ensureColor color = set (key "hex_color" % _String) color

-- | Change a task by the given edit of its current JSON, read just before writing, so changes made
--   since it was listed are kept; nothing if the task is gone.
changeTask ∷ Options → Int → (Value → Value) → IO ()
changeTask opts n f = fetchTask opts n >>= traverse_ \(value, task) → ensureChange opts task f value

ensureChange ∷ Options → Task → (Value → Value) → Value → IO ()
ensureChange opts task f task_js = when (new_task /= task_js) $ do
  putTextLn [i|Updating #{task} to #{new_task}|]
  void $ Wreq.postWith opts [i|#{url}/tasks/#{task_id}|] (encode new_task)
 where
  task_id = task.id
  new_task = f task_js

-- | Set a task's start date, which postpones it until then.
setStartDate ∷ ZonedTime → Value → Value
setStartDate time = set (key "start_date") (toJSON (Time (Just time)))

-- | Set a task's title in its full JSON, for use with 'ensureChange'.
setTitle ∷ Text → Value → Value
setTitle = set (key "title") . String

-- | Mark a task done in its full JSON, for use with 'ensureChange'.
markDone ∷ Value → Value
markDone = set (key "done") (Bool True)

-- | Delete a task for good; Vikunja has no trash.
deleteTask ∷ Options → Task → IO ()
deleteTask opts task = do
  putTextLn [i|Deleting #{task}|]
  void $ Wreq.deleteWith opts [i|#{url}/tasks/#{task_id}|]
 where
  task_id = task.id

-- | Create a task with the given title in the default project, as a subtask of the given task.
createSubtask ∷ Options → Task → Text → IO ()
createSubtask opts parent title = do
  putTextLn [i|Creating subtask #{title} of #{parent}|]
  response ←
    Wreq.asJSON =<< Wreq.putWith opts [i|#{url}/projects/#{defaultProject}/tasks|] (encode NewTask{title, description = ""})
  let CreatedTask{id = child} = response ^. lensVL responseBody
  addParent opts child parent.id

-- | All tasks of the default project that are not done.
fetchOpenTasks ∷ Options → IO (Seq Task)
fetchOpenTasks opts =
  Seq.filter (\t → not t.done) . fmap snd
    <$> fetchAll
      MkQuery
        { opts = opts & lensVL (param "filter") .~ ["done = false"]
        , path = [i|#{url}/projects/#{defaultProject}/tasks|]
        , inBuckets = False
        }

-- | A single task by id with its JSON, as 'ensureChange' needs it; 'Nothing' if Vikunja has no
--   such task.
fetchTask ∷ Options → Int → IO (Maybe (Value, Task))
fetchTask opts n = do
  response ← Wreq.getWith (opts & lensVL checkResponse ?~ (\_ _ → pure ())) [i|#{url}/tasks/#{n}|]
  case response ^. lensVL (responseStatus . statusCode) of
    404 → pure Nothing
    code
      | code >= 200 && code < 300 → do
          value ← view (lensVL responseBody) <$> Wreq.asJSON response
          case fromJSON value of
            Success task → pure (Just (value, task))
            Error err → fail [i|Decoding task #{n} failed: #{err}|]
      | otherwise → fail [i|Fetching task #{n} failed with status #{code}|]

-- | The ids of a task's parents that are not done.
openParents ∷ Task → [Int]
openParents t = [parent.id | parent ← toList (fromMaybe mempty t.related_tasks.parenttask), not parent.done]

-- | The ids of all tasks below the given one, done or not, as far as its own links and those
--   of the given tasks tell.
descendants ∷ Task → Seq Task → Set Int
descendants root tasks = go mempty (Map.findWithDefault [] root.id childrenOf)
 where
  ids = fmap (.id) . toList . fromMaybe mempty
  childrenOf =
    Map.fromListWith (<>) $
      [(t.id, ids t.related_tasks.subtask) | t ← root : toList tasks]
        <> [(parent, [t.id]) | t ← toList tasks, parent ← ids t.related_tasks.parenttask]
  go seen = \case
    [] → seen
    x : rest
      | Set.member x seen → go seen rest
      | otherwise → go (Set.insert x seen) (Map.findWithDefault [] x childrenOf <> rest)

-- | The ids of a task's ancestors and its own, following 'parenttask' through the given tasks.
ancestors ∷ Map Int Task → Task → Set Int
ancestors tasks = go mempty . pure . (.id)
 where
  go seen = \case
    [] → seen
    x : rest
      | Set.member x seen → go seen rest
      | otherwise →
          go (Set.insert x seen) (foldMap (\t → ids t.related_tasks.parenttask) (Map.lookup x tasks) <> rest)
  ids = fmap (.id) . toList . fromMaybe mempty

-- | The index of the first root list that contains the task or one of its ancestors.
treeContext ∷ [[Int]] → Map Int Task → Task → Maybe Int
treeContext rootLists tasks task = List.findIndex (any (`Set.member` family)) rootLists
 where
  family = ancestors tasks task

-- | What the watcher needs of a context in @task-matrix.json@.
data ContextLabel = MkContextLabel
  { vikunjaLabel ∷ Maybe Int
  , vikunjaRoots ∷ [Int]
  }
  deriving stock (Generic, Show)
  deriving anyclass FromJSON

-- | The part of @task-matrix.json@ that the watcher reads.
newtype ContextLabels = MkContextLabels {contexts ∷ [ContextLabel]}
  deriving stock (Generic, Show)
  deriving anyclass FromJSON

-- | The contexts in config order, from @task-matrix.json@; none if it is absent.
readContextLabels ∷ IO [ContextLabel]
readContextLabels = do
  path ← getXdgDirectory XdgConfig "task-matrix.json"
  exists ← doesFileExist path
  if exists
    then eitherDecodeFileStrict' path >>= either (fail . ((path <> ": ") <>)) (\(x ∷ ContextLabels) → pure x.contexts)
    else pure []

-- | The open tasks of the default kanban view, with their buckets.
fetchBoard ∷ Options → IO (Seq Task)
fetchBoard opts =
  Seq.filter (not . (.done)) . fmap snd
    <$> fetchAll
      MkQuery
        { opts = opts & lensVL (param "filter") .~ ["done = false"]
        , path = [i|#{url}/projects/#{defaultProject}/views/#{defaultKanban}/tasks|]
        , inBuckets = True
        }

-- | Moves the open tasks of the first bucket to the inbox and those of the second into the first.
rollover ∷ Options → Bucket → Bucket → IO ()
rollover opts current next = do
  board ← fetchBoard opts
  let moveAll source target =
        forM_ (Seq.filter ((== source) . (.bucket_id)) board) \task →
          ensureBucket opts task defaultProject defaultKanban target
  moveAll current inboxBucket
  moveAll next current

-- | Make the first task a subtask of the second, in addition to any parents it already has.
setParent ∷ Options → Task → Task → IO ()
setParent opts child parent = addParent opts child.id parent.id

addParent ∷ Options → Int → Int → IO ()
addParent opts child parent = do
  putTextLn [i|Adding parent #{parent} to task #{child}|]
  void $ Wreq.putWith opts [i|#{url}/tasks/#{child}/relations|] (encode (NewRelation parent "parenttask"))

-- | Create a task in the default project.
createTask ∷ Options → NewTask → IO ()
createTask opts task = do
  let NewTask{title} = task
  putTextLn [i|Creating task #{title}|]
  void $ Wreq.putWith opts [i|#{url}/projects/#{defaultProject}/tasks|] (encode task)

-- | A mail as a task: titled “Mail: <sender name>: <subject>”, with the mail (HTML part
--   preferred) as description.
mailTask ∷ FilePath → IO NewTask
mailTask file = do
  mailHeader ← lines <$> mshow ["-h", "from:subject", "-q", file]
  let from = maybe "" (Text.strip . Text.takeWhile (/= '<')) (Text.stripPrefix "From: " =<< viaNonEmpty head mailHeader)
      subject = fromMaybe "" $ Text.stripPrefix "Subject: " =<< viaNonEmpty head (drop 1 mailHeader)
  msg ← mshow ["-h", "from:subject:to:cc:date", "-A", "text/html:text/plain", "-N", file]
  pure NewTask{title = [i|Mail: #{from}: #{subject}|], description = Text.intercalate "\n<br>\n" (lines msg)}

-- | Run mshow without the caller's MAILFILTER, so HTML parts stay HTML.
mshow ∷ [String] → IO Text
mshow args = do
  env ← filter ((/= "MAILFILTER") . fst) <$> getEnvironment
  Text.strip . toStrict . decodeUtf8 <$> readProcessStdout_ (setEnv env (proc $(staticWhich "mshow") args))

chooseBucket ∷ UTCTime → Map Int Task → Task → Bucket
chooseBucket now ts t
  | inboxLabel `Set.member` task_labels = inboxBucket
  | isWaiting now ts t, not t.done = waitingBucket
  | isProject t, not (t.done || isMaybe t || isAwaiting t || isScheduled t) = projectBucket
  | t.bucket_id `elem` [inboxBucket, waitingBucket, projectBucket] = backlogBucket
  | otherwise = t.bucket_id
 where
  task_labels = fromMaybe mempty t.labels

chooseColor ∷ Task → Text
chooseColor t = case t.priority of
  1 → wantColor
  2 → mustColor
  3 → urgentColor
  _ → shouldColor

data Query = MkQuery
  { opts ∷ Options
  , path ∷ String
  , inBuckets ∷ Bool
  }

fetchAll ∷ Query → IO (Seq (Value, Task))
fetchAll query@MkQuery{path} = do
  r ← go 1
  putTextLn [i|Got #{length r} tasks from #{path}.|]
  pure r
 where
  go ∷ Int → IO (Seq (Value, Task))
  go n = do
    newxs ← fetchPage n
    (newxs <>)
      <$> if length newxs >= 50
        then go (n + 1)
        else pure mempty
  fetchPage n = do
    response ← Wreq.getWith (query.opts & lensVL (param "page") .~ [show n]) path
    pure $ Seq.fromList $ (if query.inBuckets then taskAndJSBucket else taskAndJS) $ response ^. lensVL responseBody

parentIsNotIdle ∷ Map Int Task → Task → Bool
parentIsNotIdle ts t =
  any (\p → not p.done && notElemOf (ix p.id % #bucket_id) projectBucket ts) . fromMaybe mempty $
    t.related_tasks.parenttask

relatedTodo ∷ Maybe (Set RelatedTask) → Bool
relatedTodo = not . all (.done) . fromMaybe mempty

isAwaiting, isBlocked, isProject, isMaybe, isCategory, isScheduled ∷ Task → Bool
isMaybe t = maybeBucket == t.bucket_id
isAwaiting t = awaitingBucket == t.bucket_id
isBlocked t = relatedTodo t.related_tasks.blocked
isProject t = relatedTodo t.related_tasks.subtask || isCategory t
isCategory t = Set.member categoryLabel (fromMaybe mempty t.labels)
isScheduled t = t.bucket_id `Set.member` scheduleBuckets

isPostponed ∷ UTCTime → Task → Bool
isPostponed now t = maybe False ((> now) . zonedTimeToUTC) (t.start_date ^? #_Time % _Just)

isUnsorted, inInbox, isWaiting ∷ UTCTime → Map Int Task → Task → Bool
isWaiting now ts t = isBlocked t || parentIsNotIdle ts t || isPostponed now t
isUnsorted now ts t =
  diffUTCTime now (t ^. #created % coerced % to (fmap zonedTimeToUTC) % non now)
    > (2 * 24 * 60 * 60)
    && not
      ( t.done
          || inInbox now ts t
          || isCategory t
          || relatedTodo t.related_tasks.parenttask
      )
inInbox now ts t =
  not (isProject t || isCategory t || isScheduled t || isMaybe t || isAwaiting t || isWaiting now ts t || t.done)

defaultProject ∷ Project
defaultProject = 33

defaultKanban ∷ View
defaultKanban = 32

updateDefaultProject ∷ Options → IO ()
updateDefaultProject opts = do
  tasks ←
    fetchAll MkQuery{opts, path = [i|#{url}/projects/#{defaultProject}/views/#{defaultKanban}/tasks|], inBuckets = True}
  let taskMap = toMapOf (folded % _2 % reindexed (.id) selfIndex) tasks
  now ← getCurrentTime
  forM_ tasks $ uncurry \value → runStateT do
    modifyM \t → ensureLabel opts t parentLabel (isProject t)
    modifyM \t → ensureLabel opts t inboxLabel (inInbox now taskMap t)
    modifyM \t → ensureLabel opts t unsortedLabel (isUnsorted now taskMap t)
    modifyM \t → ensureBucket opts t defaultProject defaultKanban (chooseBucket now taskMap t)
    get >>= \t →
      lift $
        ensureChange
          opts
          t
          (ensureColor (chooseColor t) >>> ensureRecentRepetition now t)
          value

-- | Sets each context's label on the tasks of its tree and removes it elsewhere.
updateContextLabels ∷ Options → IO ()
updateContextLabels opts = do
  contexts ← readContextLabels
  unless (null contexts) do
    board ← fetchBoard opts
    let taskMap = Map.fromList [(t.id, t) | t ← toList board]
        context = treeContext ((.vikunjaRoots) <$> contexts) taskMap
    forM_ board \task →
      forM_ (zip [0 ..] contexts) \(j, c) →
        forM_ c.vikunjaLabel \label →
          ensureLabel opts task (Label label) (Just j == context task)

update ∷ Options → IO ()
update opts = do
  updateCheckLists opts
  updateDefaultProject opts

updateCheckLists ∷ Options → IO ()
updateCheckLists opts = do
  tasks ← fetchAll MkQuery{opts, path = [i|#{url}/projects/40/tasks|], inBuckets = False}
  now ← getCurrentTime
  forM_ tasks $ \(value, t) →
    ensureChange opts t (ensureRecentRepetition now t >>> ensureUncheckedDescription now t) value

defaultOptions ∷ IO Options
defaultOptions = do
  token ← getToken
  pure $
    defaults
      & lensVL (header "Authorization") .~ [[i|Bearer #{token}|]]
      & lensVL (header "Content-Type") .~ ["application/json"]

updateLoop ∷ IO ()
updateLoop = do
  opts ← defaultOptions <&> lensVL (param "filter") .~ ["done = false"]
  forever do
    update opts
    updateContextLabels opts
    threadDelay 20_000_000
    replicateM_ 15 do
      update opts
      threadDelay 20_000_000

taskAndJS ∷ LByteString → [(Value, Task)]
taskAndJS = itoListOf (_Array % folded % selfIndex % to fromJSON % folded)

taskAndJSBucket ∷ LByteString → [(Value, Task)]
taskAndJSBucket = itoListOf (_Array % folded % key "tasks" % _Array % folded % selfIndex % to fromJSON % folded)
