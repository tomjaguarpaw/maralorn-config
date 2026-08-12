module Habitica.Webhook
  ( WebhookEvent (..)
  , TaskActivity (..)
  , GroupChat (..)
  )
where

import Data.Aeson (FromJSON (..), Value (..), withObject, (.:), (.:?))
import Data.Aeson.Optics (key, _String)
import Habitica (GroupId (..), Task (..), UserId (..))
import Optics
import Relude

{- | A payload posted by a Habitica webhook. Unknown event types decode to
'OtherEvent' rather than failing, so a webhook registered by somebody else does
not break the receiver.
-}
data WebhookEvent
  = TaskActivityEvent TaskActivity
  | GroupChatEvent GroupChat
  | -- | Carries the @webhookType@ that was not understood.
    OtherEvent Text
  deriving stock (Show, Eq)

-- | Something happened to a task of the user whose webhook fired.
data TaskActivity = MkTaskActivity
  { activity ∷ Text
  -- ^ Which change happened, e.g. @scored@ or @created@.
  , task ∷ Task
  -- ^ The task after the change.
  , groupId ∷ Maybe GroupId
  -- ^ The group owning the task; 'Nothing' for a personal task.
  , actor ∷ Maybe UserId
  -- ^ Who caused the activity, as far as the payload identifies them.
  , direction ∷ Maybe Text
  -- ^ @up@ when a todo was checked off, @down@ when it was unchecked again.
  }
  deriving stock (Show, Eq)

-- | A message posted in the chat of a group the user is a member of.
data GroupChat = MkGroupChat
  { groupName ∷ Maybe Text
  -- ^ Name of the group the message was posted in.
  , sender ∷ Maybe Text
  -- ^ Display name of the sender, absent on messages Habitica generates itself.
  , senderId ∷ Maybe Text
  -- ^ Id of the sender, the literal @system@ for messages Habitica generates itself.
  , text ∷ Text
  -- ^ The message, with Habitica’s markup already stripped where it offers that.
  }
  deriving stock (Show, Eq)

instance FromJSON WebhookEvent where
  parseJSON = withObject "WebhookEvent" \object' → do
    webhookType ← object' .: "webhookType"
    case webhookType ∷ Text of
      "taskActivity" → TaskActivityEvent <$> parseJSON (Object object')
      "groupChatReceived" → GroupChatEvent <$> parseJSON (Object object')
      other → pure (OtherEvent other)

instance FromJSON TaskActivity where
  parseJSON = withObject "TaskActivity" \object' → do
    activity ← object' .: "type"
    task ← object' .: "task"
    direction ← object' .:? "direction"
    user ∷ Maybe Value ← object' .:? "user"
    pure
      MkTaskActivity
        { activity
        , task
        , direction
        , groupId = MkGroupId <$> task.raw ^? key "group" % key "id" % _String
        , actor =
            MkUserId
              <$> ( task.raw ^? key "group" % key "completedBy" % key "userId" % _String
                      <|> (user >>= (^? key "_id" % _String))
                  )
        }

instance FromJSON GroupChat where
  parseJSON = withObject "GroupChat" \object' → do
    chat ∷ Value ← object' .: "chat"
    groupValue ∷ Maybe Value ← object' .:? "group"
    text ←
      maybe (fail "chat message without text") pure $
        chat ^? key "unformattedText" % _String <|> chat ^? key "text" % _String
    pure
      MkGroupChat
        { groupName = groupValue >>= (^? key "name" % _String)
        , sender = chat ^? key "user" % _String
        , senderId = chat ^? key "uuid" % _String
        , text
        }
