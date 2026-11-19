module StatusScript.Mode
  ( getMode
  , getWorkMode
  , workModeNow
  , workModeOption
  , setWorkMode
  , wreqOptions
  , WorkMode (..)
  , Mode (..)
  , Modes
  , workModeIcon
  , modeIcon
  , modeWarnings
  )
where

import Control.Exception (try)
import Data.Aeson (ToJSON, Value (..), eitherDecode', withObject, (.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types (Parser, parseEither)
import Data.String.Interpolate (i)
import Data.Text (strip, toLower)
import Data.Text qualified as Text
import GHC.Generics (Generically (..))
import Network.HTTP.Client (HttpException)
import Network.Wreq (defaults, getWith, header, postWith, responseBody)
import Network.Wreq qualified as Wreq
import Optics
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import StatusScript.CommandUtil (retryIndefinite)
import StatusScript.Env (Env (..))
import StatusScript.FileWatch
import StatusScript.ReflexUtil
import StatusScript.Warnings (BarDisplay (..), Warning (..))
import System.Timeout (timeout)

data Mode = DND | Normal
  deriving (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving ToJSON via (Generically Mode)

-- | The work mode chosen in Home Assistant (@input_select.working@), ordered by how much work
--   is wanted.
data WorkMode
  = -- | @Urlaub@
    Holiday
  | -- | @Verfügbar@
    Available
  | -- | @Arbeitend@
    Working
  deriving (Eq, Ord, Show, Enum, Bounded, Generic)

type Modes = (Mode, WorkMode)

getMode ∷ MonadHeadlessApp t m ⇒ Env → m (Dynamic t Mode)
getMode env =
  watchFileContents env env.homeDir ".mode" <&> fmap \case
    Nothing → Normal
    Just name →
      find (\mode → strip (toLower name) == toLower (show mode)) modes
        & fromMaybe (error [i|Unknown mode #{name}|])

modeWarnings ∷ Modes → [Warning]
modeWarnings (mode, work_mode) = catMaybes [mkWarning modeIcon mode, mkWarning workModeIcon work_mode]
 where
  mkWarning f m =
    f m <&> \g →
      MkWarning
        { group = g
        , description = [show m]
        , subgroup = Nothing
        , barDisplay = Count
        , heading = "Mode"
        }

getWorkMode ∷ MonadHeadlessApp t m ⇒ Env → m (Dynamic t WorkMode)
getWorkMode env = do
  ev ← flexiblePoll env $ retryIndefinite 60 ((,30_000_000) <$> workModeNow)
  holdDyn Available (fmapMaybe id ev)

getToken ∷ IO Text
getToken = Text.strip . decodeUtf8 <$> readFileBS "/run/agenix/home-assistant-token"

wreqOptions ∷ IO Wreq.Options
wreqOptions = do
  token ← getToken
  pure $ defaults & lensVL (header "Authorization") .~ [[i|Bearer #{token}|]]

-- | The current work mode, or 'Nothing' if Home Assistant does not answer it within two seconds or
--   answers something unknown.
workModeNow ∷ IO (Maybe WorkMode)
workModeNow = do
  opts ← wreqOptions
  response ←
    timeout 2_000_000 (try @HttpException (getWith opts "https://home.maralorn.de/api/states/input_select.working"))
  pure case response of
    Just (Right r) → rightToMaybe (parseEither parseWorkMode =<< eitherDecode' (r ^. lensVL responseBody))
    _ → Nothing

-- | The option of @input_select.working@ that stands for a work mode.
workModeOption ∷ WorkMode → Text
workModeOption = \case
  Holiday → "Urlaub"
  Available → "Verfügbar"
  Working → "Arbeitend"

-- | Choose the work mode in Home Assistant.
setWorkMode ∷ WorkMode → IO ()
setWorkMode mode = do
  opts ← wreqOptions
  void $
    postWith
      opts
      "https://home.maralorn.de/api/services/input_select/select_option"
      (Aeson.object ["entity_id" .= ("input_select.working" ∷ Text), "option" .= workModeOption mode])

parseWorkMode ∷ Value → Parser WorkMode
parseWorkMode = withObject "WorkMode" \obj → do
  workState ← obj .: "state"
  maybe (fail ("Unknown work mode state: " <> show workState)) pure (find ((== workState) . workModeOption) universe)

modeIcon ∷ Mode → Maybe Char
modeIcon = \case
  DND → Just $ toEnum 0xf15e2 -- nf-md-comment_off_outline
  Normal → Nothing

workModeIcon ∷ WorkMode → Maybe Char
workModeIcon = \case
  Holiday → Just $ toEnum 0xf1055 -- nf-md-palm_tree
  Available → Nothing
  Working → Just $ toEnum 0xf0519 -- nf-md-tie

modes ∷ [Mode]
modes = enumFrom DND
