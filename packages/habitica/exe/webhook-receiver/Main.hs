module Main (main) where

import Data.Aeson (defaultOptions, eitherDecode', eitherDecodeFileStrict')
import Data.Aeson.TH (deriveFromJSON)
import Data.Map.Strict qualified as Map
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Habitica (GroupId, Task (..), UserId (..))
import Habitica.Json (OrEmpty, orEmpty)
import Habitica.Matrix (MessageText, Session, escaped, literal, openSession, sendMessageLogging)
import Habitica.Systemd (loadCredential)
import Habitica.Webhook (GroupChat (..), TaskActivity (..), WebhookEvent (..))
import Network.HTTP.Types (status200, status404)
import Network.Wai qualified as Wai
import Network.Wai.Handler.Warp qualified as Warp
import Relude
import System.Environment qualified as Environment
import System.Exit qualified as Exit

data Config = MkConfig
  { port ∷ Int
  -- ^ Listening port; the receiver always binds to localhost only.
  , server ∷ Text
  -- ^ Base URL of the Matrix homeserver.
  , room ∷ Text
  -- ^ Internal id of the room the notifications go to.
  , groupId ∷ GroupId
  -- ^ Only completions of tasks in this group are reported.
  , userNames ∷ OrEmpty (Map UserId Text)
  -- ^ Display names for Habitica users, since the payloads only carry ids.
  }

$(deriveFromJSON defaultOptions ''Config)

main ∷ IO ()
main = do
  config ← loadConfig
  token ← loadCredential "matrix_token"
  session ← openSession config.server token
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

app ∷ Config → Session → Wai.Application
app config session request respond = case (Wai.requestMethod request, Wai.pathInfo request) of
  ("POST", ["hook"]) → do
    body ← Wai.consumeRequestBodyStrict request
    handleEvent config session body
    respond $ Wai.responseLBS status200 [] ""
  -- Answers the blackbox exporter, which probes GET / and expects a 2xx.
  ("GET", []) → respond $ Wai.responseLBS status200 [] "ok"
  _ → respond $ Wai.responseLBS status404 [] "not found"

-- | Habitica does not act on the status code, so problems are only logged.
handleEvent ∷ Config → Session → LByteString → IO ()
handleEvent config session body = case eitherDecode' body of
  Left problem → putTextLn [i|Ignoring undecodable payload (#{problem}): #{decodeUtf8 body ∷ Text}|]
  Right event → traverse_ (sendMessageLogging session config.room) (message config event)

{- | The notification an event is worth, if any. Repeats the filtering of the
registrations, which live outside this repository and can drift.
-}
message ∷ Config → WebhookEvent → Maybe MessageText
message config = \case
  TaskActivityEvent activity
    | activity.activity == "scored"
    , activity.direction /= Just "down"
    , activity.groupId == Just config.groupId →
        Just $ escaped (actorName config activity) <> literal " hat " <> escaped activity.task.text <> literal " abgehakt."
  GroupChatEvent chat
    | chat.senderId == Just "system" → Just $ escaped (unquote chat.text)
    | otherwise → Just $ escaped (fromMaybe "somebody" chat.sender) <> literal ": " <> escaped chat.text
  _ → Nothing

-- | Habitica wraps the messages it writes itself in backticks.
unquote ∷ Text → Text
unquote = Text.dropAround (== '`')

-- | Who completed a task, preferring the configured name over the raw id.
actorName ∷ Config → TaskActivity → Text
actorName config activity = fromMaybe "Somebody" do
  actor ← activity.actor
  Map.lookup actor (orEmpty config.userNames) <|> Just (coerce actor)
