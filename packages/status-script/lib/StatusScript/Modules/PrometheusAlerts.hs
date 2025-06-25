module StatusScript.Modules.PrometheusAlerts (prometheusAlerts) where

import Data.Aeson qualified as Aeson
import Data.String.Interpolate (i)
import GHC.Generics (Generically (..))
import Network.Wreq qualified as Wreq
import Optics
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Reflex.Network (networkView)
import Relude hiding (mapMaybe)
import Say (sayErr)
import StatusScript.CommandUtil
import StatusScript.Env
import StatusScript.Mode
import StatusScript.ReflexUtil
import StatusScript.Warnings

data Alert = Alert
  { annotations :: AlertAnnotations
  , status :: AlertStatus
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically Alert)

newtype AlertAnnotations = AlertAnnotations
  { description :: Maybe Text -- Description can be missing
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically AlertAnnotations)

newtype AlertStatus = AlertStatus
  { state :: AlertState
  }
  deriving stock (Eq, Show, Generic)
  deriving Aeson.FromJSON via (Generically AlertStatus)

{- | Alert states as they appear in the Prometheus/Grafana API
Note: "active" in the JSON corresponds to "Firing" in Prometheus terminology
-}
data AlertState = Active | Pending | Suppressed
  deriving stock (Eq, Show, Generic)

instance Aeson.FromJSON AlertState where
  parseJSON = Aeson.withText "AlertState" $ \case
    "active" -> pure Active
    "pending" -> pure Pending
    "suppressed" -> pure Suppressed
    other -> fail $ "Unknown alert state: " <> toString other

prometheusAlerts :: MonadHeadlessApp t m => Env -> Dynamic t Mode -> m (Dynamic t [Warning])
prometheusAlerts env mode = do
  ed <- networkView $ ffor mode \m ->
    if active_mode m
      then holdDyn [] =<< flexiblePoll env (fetchAlerts <&> mk_poll)
      else pure (constDyn [])
  join <$> holdDyn (constDyn []) ed
 where
  active_mode :: Mode -> Bool
  active_mode = \case
    Normal -> True
    Sort -> True
    Free -> True
    FreeSort -> True
    DND -> False
  mk_poll :: [Warning] -> ([Warning], Int)
  mk_poll warnings = (warnings, if null warnings then 600_000_000 else 60_000_000) -- Poll every 10 minutes if no alerts, every 60 seconds if there are alerts

fetchAlerts :: IO [Warning]
fetchAlerts = do
  result <- retryTimeout 10 30 $ do
    response <- Wreq.get "https://alerts.maralorn.de/api/v2/alerts"
    case Aeson.eitherDecode (response ^. lensVL Wreq.responseBody) of
      Left err -> fail [i|Failed to parse alerts JSON: #{err}|]
      Right alerts -> pure (filter (not . isSupressed) alerts)
  case result of
    Nothing -> do
      sayErr "Failed to fetch prometheus alerts: timeout"
      pure []
    Just alerts -> pure (mapMaybe alertToWarning alerts)

isSupressed :: Alert -> Bool
isSupressed alert = alert.status.state == Suppressed

alertToWarning :: Alert -> Maybe Warning
alertToWarning alert =
  alert.annotations.description <&> \desc ->
    MkWarning
      { description = [desc]
      , heading = "Prometheus Alerts"
      , barDisplay = Count
      , group = toEnum 0xf09e0 -- nf-md-cloud_alert
      , subgroup = Nothing
      }
