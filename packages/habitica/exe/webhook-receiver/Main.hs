module Main (main) where

import Control.Exception (Handler (..), catches, throwIO)
import Data.Aeson (FromJSON (..), eitherDecode', eitherDecodeFileStrict', withObject, (.:), (.:?))
import Data.Map.Strict qualified as Map
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Habitica (GroupId, Task (..), UserId (..))
import Habitica.Systemd (loadCredential)
import Habitica.Webhook (GroupChat (..), TaskActivity (..), WebhookEvent (..))
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (status200, status404)
import Network.Matrix.Client qualified as Matrix
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Relude
import System.Environment qualified as Environment
import System.Exit qualified as Exit
import System.Random qualified as Random

data Config = MkConfig
  { port ∷ Int
  -- ^ Listening port; the receiver always binds to localhost only.
  , server ∷ Text
  -- ^ Base URL of the Matrix homeserver.
  , room ∷ Text
  -- ^ Internal id of the room the notifications go to.
  , groupId ∷ GroupId
  -- ^ Only completions of tasks in this group are reported.
  , userNames ∷ Map UserId Text
  -- ^ Display names for Habitica users, since the payloads only carry ids.
  }

instance FromJSON Config where
  parseJSON = withObject "Config" \object' → do
    port ← object' .: "port"
    server ← object' .: "server"
    room ← object' .: "room"
    groupId ← object' .: "groupId"
    userNames ← object' .:? "userNames"
    pure MkConfig{port, server, room, groupId, userNames = fromMaybe mempty userNames}

-- | A message in both the plain text and the HTML representation Matrix wants.
type MessageText = (Text, Text)

-- | Raised when the homeserver rejects a request; caught where it is sent.
newtype MatrixFailure = MkMatrixFailure Text
  deriving stock Show
  deriving anyclass Exception

main ∷ IO ()
main = do
  config ← loadConfig
  token ← loadCredential "matrix_token"
  session ← Matrix.createSession config.server (Matrix.MatrixToken token)
  let port = config.port
  putTextLn [i|Listening on 127.0.0.1:#{port}|]
  Warp.runSettings
    (Warp.setHost "127.0.0.1" $ Warp.setPort port Warp.defaultSettings)
    (app config session)

loadConfig ∷ IO Config
loadConfig =
  Environment.getArgs >>= \case
    [path] → eitherDecodeFileStrict' path >>= either (Exit.die . ("unusable config: " <>)) pure
    _ → Exit.die "usage: habitica-webhook-receiver CONFIG_FILE"

app ∷ Config → Matrix.ClientSession → Wai.Application
app config session request respond = case (Wai.requestMethod request, Wai.pathInfo request) of
  ("POST", ["hook"]) → do
    body ← Wai.consumeRequestBodyStrict request
    handleEvent config session body
    respond $ Wai.responseLBS status200 [] ""
  _ → respond $ Wai.responseLBS status404 [] "not found"

{- | Post what the payload deserves to Matrix. Habitica does not act on the
status code, so decoding and delivery problems are logged instead of reported.
-}
handleEvent ∷ Config → Matrix.ClientSession → LByteString → IO ()
handleEvent config session body = case eitherDecode' body of
  Left problem → putTextLn [i|Ignoring undecodable payload (#{problem}): #{decodeUtf8 body ∷ Text}|]
  Right event → traverse_ (sendMessage session config.room) (message config event)

{- | The notification an event is worth, if any. Filters here duplicate the
options given at registration time, because those live outside this repository
and are spread over the accounts of everybody taking part.
-}
message ∷ Config → WebhookEvent → Maybe MessageText
message config = \case
  TaskActivityEvent activity
    | activity.activity == "scored"
    , activity.direction /= Just "down"
    , activity.groupId == Just config.groupId →
        Just $ bold (actorName config activity) <> literal " hat " <> escaped activity.task.text <> literal " abgehakt."
  -- Every chat message is forwarded, including the ones Habitica writes itself
  -- about quests and boss damage. Filtering by sender is not an option either:
  -- the chat webhook is registered once for everybody, so it would drop exactly
  -- the messages of whoever registered it.
  GroupChatEvent chat
    | chat.senderId == Just "system" → Just $ literal "ℹ️ " <> escaped (unquote chat.text)
    | otherwise →
        Just $ literal "💬 " <> bold (fromMaybe "somebody" chat.sender) <> literal ": " <> escaped chat.text
  _ → Nothing

-- | Habitica wraps its own messages in backticks, which Matrix has no use for.
unquote ∷ Text → Text
unquote = Text.dropAround (== '`')

-- | Who completed a task, preferring the configured name over the raw id.
actorName ∷ Config → TaskActivity → Text
actorName config activity = fromMaybe "Somebody" do
  actor ← activity.actor
  Map.lookup actor config.userNames <|> Just (coerce actor)

sendMessage ∷ Matrix.ClientSession → Text → MessageText → IO ()
sendMessage session room (text, html) = do
  putTextLn text
  txnId ← Matrix.TxnID . show <$> Random.randomRIO (1000000 ∷ Int, 9999999 ∷ Int)
  void
    ( unwrapMatrixError $
        Matrix.sendMessage
          session
          (Matrix.RoomID room)
          ( Matrix.EventRoomMessage $
              Matrix.RoomMessageText $
                Matrix.MessageText text Matrix.NoticeType (Just "org.matrix.custom.html") (Just html)
          )
          txnId
    )
    `catches` [ Handler \(MkMatrixFailure problem) → putTextLn [i|Matrix refused the message: #{problem}|]
              , Handler \(problem ∷ HTTP.HttpException) → putTextLn [i|Could not reach Matrix: #{problem}|]
              ]

unwrapMatrixError ∷ Matrix.MatrixIO a → IO a
unwrapMatrixError action = Matrix.retry action >>= either (throwIO . MkMatrixFailure . show) pure

-- | Foreign text, which must not be able to inject markup.
escaped ∷ Text → MessageText
escaped text = (text, escapeHtml text)

-- | Text of our own, which needs no escaping.
literal ∷ Text → MessageText
literal text = (text, text)

bold ∷ Text → MessageText
bold text = (text, [i|<b>#{escapeHtml text}</b>|])

escapeHtml ∷ Text → Text
escapeHtml = Text.replace ">" "&gt;" . Text.replace "<" "&lt;" . Text.replace "&" "&amp;"
