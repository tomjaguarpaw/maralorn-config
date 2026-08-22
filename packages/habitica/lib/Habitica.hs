module Habitica
  ( apiUrl
  , Credentials (..)
  , Habitica
  , runHabitica
  , GroupId (..)
  , TaskId (..)
  , UserId (..)
  , NewTodo (..)
  , newTodo
  , Task (..)
  , HabiticaError (..)
  , createGroupTodo
  , assignTask
  , groupTodos
  )
where

import Bluefin.Compound
  ( Handle (..)
  , OneWayCoercible (..)
  , handleOneWayCoercible
  , mapHandle
  , oneWayCoercibleTrustMe
  , useImplIn
  )
import Bluefin.Eff (Eff, type (:&), type (:>))
import Bluefin.IO (IOE, effIO)
import Control.Exception (throwIO)
import Data.Aeson
  ( FromJSON (..)
  , FromJSONKey
  , Result (..)
  , ToJSON (..)
  , Value (..)
  , eitherDecode'
  , encode
  , fromJSON
  , object
  , withObject
  , (.:)
  , (.=)
  )
import Data.Aeson.Optics (key)
import Data.String.Interpolate (i)
import Data.Time (Day)
import Network.Wreq (Options, defaults, getWith, header, postWith, responseBody)
import Optics
import Relude hiding (Handle)

-- | Base URL of the Habitica REST API, without a trailing slash.
apiUrl ∷ Text
apiUrl = "https://habitica.maralorn.de/api/v3"

-- | The UUID of a group, as shown in the group’s URL in the web UI.
newtype GroupId = MkGroupId Text
  deriving newtype (Show, Eq, Ord, IsString, ToJSON, FromJSON)

-- | The UUID of a task.
newtype TaskId = MkTaskId Text
  deriving newtype (Show, Eq, Ord, IsString, ToJSON, FromJSON)

-- | The UUID of a user, i.e. what the web UI calls the User ID.
newtype UserId = MkUserId Text
  deriving newtype (Show, Eq, Ord, IsString, ToJSON, FromJSON, FromJSONKey)

-- | An API login, found in the web UI under Settings → Site Data → API.
data Credentials = MkCredentials
  { userId ∷ UserId
  -- ^ The user the requests are made as.
  , apiToken ∷ Text
  -- ^ The secret API token belonging to 'userId'.
  }

{- | Raised when a response does not have its documented shape. Failing requests
surface as the @HttpException@ wreq throws for non-2xx responses instead.
-}
newtype HabiticaError = MkHabiticaError Text
  deriving stock Show
  deriving anyclass Exception

-- | Capability to talk to the Habitica API as one fixed user.
data Habitica e = MkHabitica
  { credentials ∷ Credentials
  -- ^ Sent as authentication headers with every request.
  , io ∷ IOE e
  -- ^ Left unhandled, so callers still run their own 'Bluefin.Eff.runEff'.
  }

instance Handle Habitica where
  handleImpl = handleOneWayCoercible

instance e :> es ⇒ OneWayCoercible (Habitica e) (Habitica es) where
  oneWayCoercibleImpl = oneWayCoercibleTrustMe \habitica → MkHabitica habitica.credentials (mapHandle habitica.io)

-- | Provide the 'Habitica' capability for the given login.
runHabitica ∷ e1 :> es ⇒ IOE e1 → Credentials → (∀ e. Habitica e → Eff (e :& es) r) → Eff es r
runHabitica io credentials useHabitica = useImplIn useHabitica (MkHabitica credentials (mapHandle io))

-- | A task as the API returned it.
data Task = MkTask
  { taskId ∷ TaskId
  -- ^ Server-assigned UUID, needed to address the task in later requests.
  , text ∷ Text
  -- ^ Title of the task.
  , raw ∷ Value
  -- ^ The complete task object, for the many fields this module does not model.
  }
  deriving stock (Show, Eq)

instance FromJSON Task where
  parseJSON = withObject "Task" \object' → do
    taskId ← object' .: "_id"
    text ← object' .: "text"
    pure MkTask{taskId, text, raw = Object object'}

{- | A todo to be created. Use 'newTodo' instead of the constructor to get the
optional fields defaulted.
-}
data NewTodo = MkNewTodo
  { text ∷ Text
  -- ^ Title of the todo.
  , notes ∷ Maybe Text
  -- ^ Description shown below the title.
  , date ∷ Maybe Day
  -- ^ Due date.
  , priority ∷ Maybe Double
  -- ^ Difficulty, one of 0.1, 1, 1.5 or 2; the server defaults to 1.
  }
  deriving stock (Show, Eq)

instance ToJSON NewTodo where
  toJSON todo =
    object $
      [ "text" .= todo.text
      , "type" .= ("todo" ∷ Text)
      ]
        <> catMaybes
          [ ("notes" .=) <$> todo.notes
          , ("date" .=) <$> todo.date
          , ("priority" .=) <$> todo.priority
          ]

-- | A todo with only its title set.
newTodo ∷ Text → NewTodo
newTodo text = MkNewTodo{text, notes = Nothing, date = Nothing, priority = Nothing}

{- | Create a todo owned by a group. Requires the group to have a group plan and
the credentials to be its leader’s or a manager’s.
-}
createGroupTodo ∷ e :> es ⇒ Habitica e → GroupId → NewTodo → Eff es Task
createGroupTodo habitica (MkGroupId groupId) todo =
  post habitica [i|/tasks/group/#{groupId}|] (toJSON todo) >>= decodeData habitica

{- | Add users to the assignees of a group task; already assigned users stay.
Requires the credentials to be the group leader’s or a manager’s.
-}
assignTask ∷ e :> es ⇒ Habitica e → TaskId → [UserId] → Eff es Task
assignTask habitica (MkTaskId task) users =
  post habitica [i|/tasks/#{task}/assign|] (toJSON users) >>= decodeData habitica

{- | The todos of a group that are still open. A todo assigned to several users
counts as done, and thus drops out, only once all of them have completed it.
-}
groupTodos ∷ e :> es ⇒ Habitica e → GroupId → Eff es [Task]
groupTodos habitica (MkGroupId groupId) =
  fetch habitica [i|/tasks/group/#{groupId}?type=todos|] >>= decodeData habitica

-- | POST a body to a path below 'apiUrl' and return the response’s @data@ field.
post ∷ e :> es ⇒ Habitica e → Text → Value → Eff es Value
post habitica path body = do
  response ← effIO habitica.io $ postWith (options habitica.credentials) [i|#{apiUrl}#{path}|] (encode body)
  dataField habitica (response ^. lensVL responseBody)

{- | GET a path below 'apiUrl', query string included, and return the response’s
@data@ field.
-}
fetch ∷ e :> es ⇒ Habitica e → Text → Eff es Value
fetch habitica path = do
  response ← effIO habitica.io $ getWith (options habitica.credentials) [i|#{apiUrl}#{path}|]
  dataField habitica (response ^. lensVL responseBody)

-- | Unwrap the envelope every endpoint answers with.
dataField ∷ e :> es ⇒ Habitica e → LByteString → Eff es Value
dataField habitica body = do
  envelope ← either (throw habitica . toText) pure $ eitherDecode' @Value body
  maybe (throw habitica [i|response without data field: #{encode envelope}|]) pure (envelope ^? key "data")

-- | Interpret the @data@ field of a response.
decodeData ∷ (e :> es, FromJSON a) ⇒ Habitica e → Value → Eff es a
decodeData habitica raw = case fromJSON raw of
  Success value → pure value
  Error message → throw habitica [i|unexpected response data (#{message}): #{encode raw}|]

throw ∷ e :> es ⇒ Habitica e → Text → Eff es a
throw habitica = effIO habitica.io . throwIO . MkHabiticaError

-- | Options carrying the authentication headers every endpoint requires.
options ∷ Credentials → Options
options MkCredentials{userId = MkUserId user, apiToken} =
  defaults
    & lensVL (header "x-api-user")
      .~ [encodeUtf8 user]
    & lensVL (header "x-api-key")
      .~ [encodeUtf8 apiToken]
    & lensVL (header "x-client")
      .~ [[i|#{user}-habitica-hs|]]
    & lensVL (header "Content-Type")
      .~ ["application/json"]
