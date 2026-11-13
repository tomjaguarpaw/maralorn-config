-- | Joined Matrix rooms with messages that notify the user since the room was last marked done, or since the user last read it. Read and done state live on the homeserver: the read receipt Element shares, and room account data; encrypted messages are shown as the local gomuks client decrypted them.
module Inbox.Matrix (matrixQueue) where

import Control.Monad (foldM)
import Data.Aeson (Value (..), eitherDecode', encode, object, parseJSON, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither, parseMaybe)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Time (UTCTime, getZonedTime, utcToLocalZonedTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Inbox (Action (..), Item (..), Queue (..), plainTypst, shortDate, typstLiteral, typstText, withNote)
import Inbox.Matrix.Decrypted (Decrypted (..), decryptedEvents)
import Inbox.Matrix.PushRules (Context (..), PushRules, notifies, parsePushRules)
import Network.HTTP.Types.URI (urlEncode)
import Network.Wreq (Options)
import Network.Wreq qualified as Wreq
import Optics (lensVL, (.~), (^.))
import Relude
import Vikunja (NewTask (..), createTask)

-- | A joined room as synced.
data Room = MkRoom
  { id ∷ Text
  -- ^ The room id, e.g. @!abc:maralorn.de@.
  , name ∷ Text
  -- ^ The room's name, else its canonical alias, else the other members' names, else its id.
  , messages ∷ [Message]
  -- ^ The synced messages, oldest first, decrypted where possible, without edits and redacted events.
  , done ∷ Maybe Text
  -- ^ The event id “Erledigt” stored for the room, or, when that event is synced but not among
  --   'messages' (e.g. redacted since), the newest message before it.
  , readAt ∷ Maybe UTCTime
  -- ^ When the user last sent a read receipt for the room's main timeline.
  , context ∷ Context
  -- ^ What the push rules need to know about the room.
  }

-- | A message event in a room.
data Message = MkMessage
  { eventId ∷ Text
  , sender ∷ Text
  -- ^ The sender's display name in the room, else their Matrix id.
  , sentAt ∷ UTCTime
  , body ∷ Text
  -- ^ The text shown: the content's @body@, or a placeholder for an event that could not be decrypted.
  , event ∷ Value
  -- ^ The event as synced, with @room_id@ added and, when decrypted, its type and content replaced, for the push rules.
  }

-- | The queue of rooms with pending notifying messages, oldest first. \"Aufgabe\" creates its task with the given options.
matrixQueue ∷ Options → Queue
matrixQueue opts =
  MkQueue
    { name = "Matrix"
    , unread = False
    , fetch = do
        (rules, rooms) ← fetchRooms
        let pending = [(room, ms) | room ← rooms, Just ms ← [nonEmpty (pendingMessages rules room)]]
        pure . fromList $ uncurry (roomItem opts) <$> sortOn (\(_, ms) → head ms & (.sentAt)) pending
    }

-- | The wreq options carrying the homeserver access token.
matrixOptions ∷ IO Options
matrixOptions = do
  token ← Text.strip . decodeUtf8 <$> readFileBS (toString tokenFile)
  pure $ Wreq.defaults & lensVL (Wreq.header "Authorization") .~ [encodeUtf8 ("Bearer " <> token)]

-- | The URL of a client-server API endpoint.
endpoint ∷ Text → String
endpoint path = toString (homeserver <> "/_matrix/client/v3" <> path)

-- | The user's push rules and joined rooms, from the homeserver and gomuks.
fetchRooms ∷ IO (PushRules, [Room])
fetchRooms = do
  opts ← matrixOptions
  let getJson path params = do
        response ← Wreq.getWith (opts & lensVL Wreq.params .~ params) (endpoint path)
        either fail pure (eitherDecode' (response ^. lensVL Wreq.responseBody))
  rules ← either fail pure . parseEither parsePushRules =<< getJson "/pushrules/" []
  profile ← getJson ("/profile/" <> enc user <> "/displayname") []
  sync ←
    getJson
      "/sync"
      [("timeout", "0"), ("set_presence", "offline"), ("filter", decodeUtf8 (encode syncFilter))]
  let joined = [(Key.toText roomId, room) | (roomId, room) ← maybe [] objectItems (valueAt ["rooms", "join"] sync)]
      encrypted =
        [ eventId
        | (_, room) ← joined
        , ev ← listAt ["timeline", "events"] room
        , textAt ["type"] ev == Just "m.room.encrypted"
        , Just eventId ← [textAt ["event_id"] ev]
        ]
  decrypted ← decryptedEvents encrypted
  pure (rules, uncurry (parseRoom (present (textAt ["displayname"] profile)) decrypted) <$> joined)

-- | The sync filter: only what the queue looks at.
syncFilter ∷ Value
syncFilter =
  object
    [ "presence" .= object ["types" .= ([] ∷ [Text])]
    , "account_data" .= object ["types" .= ([] ∷ [Text])]
    , "room"
        .= object
          [ "timeline"
              .= object ["limit" .= timelineLimit, "types" .= (["m.room.message", "m.room.encrypted", "m.sticker"] ∷ [Text])]
          , "state"
              .= object
                [ "lazy_load_members" .= True
                , "types" .= (["m.room.member", "m.room.name", "m.room.canonical_alias", "m.room.power_levels"] ∷ [Text])
                ]
          , "ephemeral" .= object ["types" .= (["m.receipt"] ∷ [Text])]
          , "account_data" .= object ["types" .= [doneType]]
          ]
    ]

-- | A joined room from its sync section, with the given decrypted events merged in.
parseRoom ∷ Maybe Text → Map Text Decrypted → Text → Value → Room
parseRoom displayName decrypted roomId room =
  MkRoom
    { id = roomId
    , name =
        fromMaybe
          roomId
          (asum [present (stateText "m.room.name" "name"), present (stateText "m.room.canonical_alias" "alias"), heroNames])
    , messages = mapMaybe message timeline
    , done = anchor <$> storedDone
    , readAt = viaNonEmpty head (sortOn Down receipts)
    , context =
        MkContext
          { user
          , displayName
          , memberCount = valueAt ["summary", "m.joined_member_count"] room >>= parseMaybe parseJSON
          , powerLevels =
              fromMaybe
                Null
                ( listToMaybe
                    [content | ev ← stateEvents, textAt ["type"] ev == Just "m.room.power_levels", Just content ← [valueAt ["content"] ev]]
                )
          }
    }
 where
  timeline = listAt ["timeline", "events"] room
  storedDone =
    listToMaybe
      [ eventId
      | ev ← listAt ["account_data", "events"] room
      , textAt ["type"] ev == Just doneType
      , Just eventId ← [textAt ["content", "event_id"] ev]
      ]
  anchor ev = case break (\raw → textAt ["event_id"] raw == Just ev) timeline of
    (before, at : _) → maybe ev (.eventId) (viaNonEmpty last (mapMaybe message (before <> [at])))
    (_, []) → ev
  stateEvents = listAt ["state", "events"] room
  stateText kind key = listToMaybe [t | ev ← stateEvents, textAt ["type"] ev == Just kind, Just t ← [textAt ["content", key] ev]]
  names =
    Map.fromList
      [ (member, nick)
      | ev ← stateEvents
      , textAt ["type"] ev == Just "m.room.member"
      , Just member ← [textAt ["state_key"] ev]
      , Just nick ← [present (textAt ["content", "displayname"] ev)]
      ]
  nameOf member = Map.findWithDefault member member names
  heroNames = case [nameOf hero | String hero ← listAt ["summary", "m.heroes"] room] of
    [] → Nothing
    heroes → Just (Text.intercalate ", " heroes)
  receipts =
    [ fromMillis ts
    | ev ← listAt ["ephemeral", "events"] room
    , textAt ["type"] ev == Just "m.receipt"
    , (_, byType) ← maybe [] objectItems (valueAt ["content"] ev)
    , kind ← ["m.read", "m.read.private"]
    , Just entry ← [valueAt [kind, user] byType]
    , textAt ["thread_id"] entry `elem` [Nothing, Just "main"]
    , Just ts ← [valueAt ["ts"] entry >>= parseMaybe parseJSON]
    ]
  message raw = do
    eventId ← textAt ["event_id"] raw
    from ← textAt ["sender"] raw
    ts ← valueAt ["origin_server_ts"] raw >>= parseMaybe parseJSON
    let merged = case Map.lookup eventId decrypted of
          Just d → setKey "type" (String d.eventType) (setKey "content" d.content withRoom)
          Nothing → withRoom
        withRoom = setKey "room_id" (String roomId) raw
        kind = textAt ["type"] merged
    guard (isNothing (valueAt ["unsigned", "redacted_because"] merged))
    guard (textAt ["content", "m.relates_to", "rel_type"] merged /= Just "m.replace")
    guard (kind `elem` map Just ["m.room.message", "m.sticker", "m.room.encrypted"])
    pure
      MkMessage
        { eventId
        , sender = nameOf from
        , sentAt = fromMillis ts
        , body = if kind == Just "m.room.encrypted" then undecrypted else fromMaybe "" (textAt ["content", "body"] merged)
        , event = merged
        }
  setKey key value = \case
    Object o → Object (KeyMap.insert key value o)
    other → other

-- | The messages of the room that notify and still need attention: those after the stored done
--   event, or without one, those after the last read receipt.
pendingMessages ∷ PushRules → Room → [Message]
pendingMessages rules room = filter (\m → notifies rules room.context m.event) candidates
 where
  candidates = case (room.done, room.readAt) of
    (Just ev, _) → case break (\m → m.eventId == ev) (reverse room.messages) of
      (_, []) → room.messages
      (newer, _) → reverse newer
    (Nothing, Just t) → filter (\m → m.sentAt > t) room.messages
    (Nothing, Nothing) → room.messages

-- | The item for a room: its recent pending messages, with a link to the room.
roomItem ∷ Options → Room → NonEmpty Message → Item
roomItem opts room pending =
  MkItem
    { key = "matrix:" <> (last pending).eventId
    , version = ""
    , context = Nothing
    , open = do
        now ← getZonedTime
        let older = length pending - shownMessages
            header = "#link(" <> typstLiteral (matrixTo room (last pending)) <> ", strong(" <> typstLiteral room.name <> "))"
        shown ← forM (drop older (toList pending)) \m → do
          sent ← utcToLocalZonedTime m.sentAt
          pure $ "#strong(" <> typstLiteral m.sender <> ") " <> typstText (shortDate now sent) <> "\n\n" <> plainTypst m.body
        pure
          ( Text.intercalate "\n\n" ([header] <> [typstText ("[… " <> show older <> " ältere Nachrichten]") | older > 0] <> shown)
          , roomActions opts room pending
          )
    }

-- | What can be done with a room: mark it done, or turn it into a task and mark it done.
roomActions ∷ Options → Room → NonEmpty Message → Seq (Text, Action)
roomActions opts room pending =
  fromList
    [ ("Erledigt", Act (markDone room))
    ,
      ( "Aufgabe"
      , Ask "Notiz zur Aufgabe (leer: keine)" "" \note →
          Right (Act (createTask opts (withNote note (roomTask room pending)) >> markDone room))
      )
    ]

-- | The task for a room: a link to it and the pending messages.
roomTask ∷ Room → NonEmpty Message → NewTask
roomTask room pending =
  NewTask
    { title = "Matrix: " <> room.name
    , description =
        Text.intercalate "\n<br>\n" $
          ("<a href=\"" <> html (matrixTo room (last pending)) <> "\">" <> html room.name <> "</a>")
            : [html m.sender <> ": " <> html m.body | m ← toList pending]
    }
 where
  html = Text.concatMap \case
    '&' → "&amp;"
    '<' → "&lt;"
    '>' → "&gt;"
    '"' → "&quot;"
    c → Text.singleton c

-- | Mark the room's newest message as read and done on the homeserver.
markDone ∷ Room → IO ()
markDone room = forM_ (viaNonEmpty last room.messages) \latest → do
  opts ← matrixOptions
  void . Wreq.postWith opts (endpoint ("/rooms/" <> enc room.id <> "/read_markers")) $
    object ["m.fully_read" .= latest.eventId, "m.read" .= latest.eventId]
  void . Wreq.putWith opts (endpoint ("/user/" <> enc user <> "/rooms/" <> enc room.id <> "/account_data/" <> doneType)) $
    object ["event_id" .= latest.eventId]

-- | A matrix.to link to a message.
matrixTo ∷ Room → Message → Text
matrixTo room m = "https://matrix.to/#/" <> enc room.id <> "/" <> enc m.eventId <> "?via=maralorn.de"

-- | Percent-encode text for a URL path segment.
enc ∷ Text → Text
enc = decodeUtf8 . urlEncode False . encodeUtf8

-- | The value at a path of object keys.
valueAt ∷ [Text] → Value → Maybe Value
valueAt path value = foldM step value path
 where
  step (Object o) key = KeyMap.lookup (Key.fromText key) o
  step _ _ = Nothing

-- | The string at a path of object keys.
textAt ∷ [Text] → Value → Maybe Text
textAt path value = case valueAt path value of
  Just (String t) → Just t
  _ → Nothing

-- | The elements of the array at a path of object keys; empty when there is none.
listAt ∷ [Text] → Value → [Value]
listAt path value = case valueAt path value of
  Just (Array a) → toList a
  _ → []

-- | The entries of an object; empty for other values.
objectItems ∷ Value → [(Key.Key, Value)]
objectItems = \case
  Object o → KeyMap.toList o
  _ → []

-- | Treat an empty string as missing.
present ∷ Maybe Text → Maybe Text
present = mfilter (not . Text.null)

-- | A Matrix timestamp, milliseconds since the epoch.
fromMillis ∷ Integer → UTCTime
fromMillis ms = posixSecondsToUTCTime (fromIntegral ms / 1000)

homeserver, user, doneType, tokenFile, undecrypted ∷ Text
homeserver = "https://matrix.maralorn.de"
user = "@maralorn:maralorn.de"
doneType = "de.maralorn.inbox.done"
tokenFile = "/run/agenix/matrix-inbox-token"
undecrypted = "[nicht entschlüsselt]"

timelineLimit, shownMessages ∷ Int
timelineLimit = 30
shownMessages = 10
