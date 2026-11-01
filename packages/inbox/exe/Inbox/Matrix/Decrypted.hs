-- | Decrypted encrypted Matrix events, read from the database of the gomuks client on this machine, which holds the keys.
module Inbox.Matrix.Decrypted (Decrypted (..), decryptedEvents) where

import Data.Aeson (Value, decodeStrict')
import Data.Map.Strict qualified as Map
import Database.SQLite.Simple (Only (..), execute_, query, withConnection)
import Relude
import System.Directory (XdgDirectory (..), doesFileExist, getXdgDirectory)

-- | An encrypted event's decrypted type and content, as gomuks stored them.
data Decrypted = MkDecrypted
  { eventType ∷ Text
  -- ^ E.g. @m.room.message@.
  , content ∷ Value
  -- ^ The decrypted content, without reply fallback.
  }

-- | The decrypted events among the given event ids, by event id. Empty while gomuks has no database.
decryptedEvents ∷ [Text] → IO (Map Text Decrypted)
decryptedEvents [] = pure mempty
decryptedEvents ids = do
  database ← databasePath
  exists ← doesFileExist database
  if exists
    then withConnection (databaseUri database) \conn → do
      execute_ conn "PRAGMA busy_timeout = 5000"
      fmap (Map.fromList . catMaybes) . forM ids $ \eventId → do
        rows ←
          query
            conn
            "SELECT decrypted_type, decrypted FROM event WHERE event_id = ? AND decrypted IS NOT NULL AND decrypted_type IS NOT NULL"
            (Only eventId)
            ∷ IO [(Text, Text)]
        pure $
          (eventId,)
            <$> listToMaybe (mapMaybe (\(eventType, raw) → MkDecrypted eventType <$> decodeStrict' (encodeUtf8 raw)) rows)
    else pure mempty

-- | Gomuks's database, in the data directory gomuks uses when no @GOMUKS_*@ variable is set.
databasePath ∷ IO FilePath
databasePath = getXdgDirectory XdgData "gomuks/gomuks.db"

-- | The database at the given path opened read-only, so closing the connection never touches gomuks's write-ahead log.
databaseUri ∷ FilePath → String
databaseUri database = "file:" <> database <> "?mode=ro"
