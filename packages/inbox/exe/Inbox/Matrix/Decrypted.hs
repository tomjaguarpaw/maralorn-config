-- | Decrypted encrypted Matrix events, read from the database of the gomuks client on this machine, which holds the keys.
module Inbox.Matrix.Decrypted (Decrypted (..), decryptedEvents) where

import Data.Aeson (Value, decodeStrict')
import Data.Map.Strict qualified as Map
import Database.SQLite.Simple (Only (..), query, withConnection)
import Relude
import System.Directory (doesFileExist)

-- | The plaintext of an encrypted event.
data Decrypted = MkDecrypted
  { eventType ∷ Text
  , content ∷ Value
  }

-- | Gomuks's database.
database ∷ FilePath
database = "/var/lib/gomuks/data/gomuks.db"

-- | The decrypted events among the given event ids, by event id. Empty while gomuks has no database.
decryptedEvents ∷ [Text] → IO (Map Text Decrypted)
decryptedEvents [] = pure mempty
decryptedEvents ids = do
  exists ← doesFileExist database
  if exists
    then withConnection database \conn →
      fmap (Map.fromList . catMaybes) . forM ids $ \eventId → do
        rows ←
          query conn "SELECT decrypted_type, decrypted FROM event WHERE event_id = ? AND decrypted IS NOT NULL" (Only eventId)
            ∷ IO [(Text, Text)]
        pure $
          (eventId,)
            <$> listToMaybe (mapMaybe (\(eventType, raw) → MkDecrypted eventType <$> decodeStrict' (encodeUtf8 raw)) rows)
    else pure mempty
