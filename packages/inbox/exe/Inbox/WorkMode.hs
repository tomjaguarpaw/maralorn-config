-- | The work mode chosen in Home Assistant (@input_select.working@).
module Inbox.WorkMode (WorkMode (..), fetchWorkMode) where

import Control.Exception (try)
import Data.Aeson (Value, eitherDecode', withObject, (.:))
import Data.Aeson.Types (Parser, parseEither)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Network.HTTP.Client (HttpException)
import Network.Wreq qualified as Wreq
import Optics (lensVL, (.~), (^.))
import Relude

-- | Ordered by how much work is wanted, so a queue can be shown from some mode on.
data WorkMode
  = -- | @Urlaub@
    Holiday
  | -- | @Verfügbar@
    Available
  | -- | @Arbeitend@
    Working
  deriving stock (Eq, Ord, Show)

-- | The current work mode, 'Available' if Home Assistant cannot be reached or answers
--   something unknown.
fetchWorkMode ∷ IO WorkMode
fetchWorkMode = do
  token ← Text.strip . decodeUtf8 <$> readFileBS "/run/agenix/home-assistant-token"
  let opts = Wreq.defaults & lensVL (Wreq.header "Authorization") .~ [[i|Bearer #{token}|]]
  response ← try @HttpException (Wreq.getWith opts "https://home.maralorn.de/api/states/input_select.working")
  pure case response of
    Left _ → Available
    Right r → fromRight Available (parseEither parseWorkMode =<< eitherDecode' (r ^. lensVL Wreq.responseBody))

parseWorkMode ∷ Value → Parser WorkMode
parseWorkMode = withObject "WorkMode" \obj → do
  workState ← obj .: "state"
  case workState of
    "Urlaub" → pure Holiday
    "Verfügbar" → pure Available
    "Arbeitend" → pure Working
    other → fail ("Unknown work mode: " <> toString @Text other)
