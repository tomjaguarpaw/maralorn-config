module StatusScript.Notify (notifyHomeAssistant) where

import Control.Exception.Safe (tryAny)
import Data.Aeson (Options (..), ToJSON (..), defaultOptions, encode, genericToJSON)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import GHC.Generics (Generically (..))
import Network.Wreq (defaults, header, postWith)
import Network.Wreq qualified as Wreq
import Optics
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import StatusScript.Env
import StatusScript.Modules.Mail
import StatusScript.Modules.Vikunja
import StatusScript.ReflexUtil
import StatusScript.Warnings

data Notification = MkNotification
  { message :: Text
  , data' :: NotificationData
  }
  deriving stock (Show, Eq, Generic)

instance ToJSON Notification where
  toJSON = genericToJSON (defaultOptions{fieldLabelModifier = filter (/= '\'')})

data NotificationData = MkNotificationData
  { notification_icon :: Text
  {- ^ e.g. "mdi:list-status" See: https://pictogrammers.com/library/mdi/
  | To replace or update
  -}
  , tag :: Text
  , subject :: Text
  -- ^ A summary displayed for collapsed message
  , color :: Text
  -- ^ e.g. "red" or "#ff0000"
  , persistent :: Bool
  -- ^ Probably a no-op on modern Android
  , sticky :: Bool
  -- ^ Keep notification when clicked
  }
  deriving stock (Show, Eq, Generic)
  deriving ToJSON via (Generically NotificationData)

getToken :: IO Text
getToken = Text.strip . decodeUtf8 <$> readFileBS "/run/agenix/home-assistant-token"

wreqOptions :: IO Wreq.Options
wreqOptions = do
  token <- getToken
  pure $ defaults & lensVL (header "Authorization") .~ [[i|Bearer #{token}|]]

mkNotification :: Bool -> [Warning] -> Notification
mkNotification with_unread w' =
  MkNotification
    { message =
        Text.unlines $
          warnings <&> \ws ->
            Text.filter (/= taskChar) $
              "<b>"
                <> (head ws).heading
                <> ":</b> "
                <> Text.intercalate " <b>|</b> " (foldMap (take 1 . (.description)) ws)
    , data' =
        MkNotificationData
          { notification_icon
          , tag = "status"
          , subject = Text.unwords $ warnings <&> \ws -> (head ws).heading <> " " <> show (length ws)
          , color = "white"
          , persistent = True
          , sticky = True
          }
    }
 where
  warnings = warningSections w
  w
    | with_unread = w'
    | otherwise = filter (hasn't (#subgroup % _Just % only unreadChar)) w'
  notification_icon
    | elemOf (folded % #subgroup % _Just) unreadChar w = "mdi:new-box"
    | elemOf (folded % #heading) "Checklisten" w = "mdi:clipboard-list-outline"
    | null warnings = "mdi:check-all"
    | otherwise = "mdi:format-list-checks"

notifyHomeAssistant :: MonadHeadlessApp t m => Env -> Dynamic t [Warning] -> m ()
notifyHomeAssistant env warnings = do
  opts <- liftIO wreqOptions
  forM_ [("pegasus", True), ("kalliope", False)] \(device, with_unread) -> do
    notify_ev <- updated <$> holdUniqDyn (mkNotification with_unread <$> warnings)
    notification_b <- hold (mkNotification False []) notify_ev
    rec result_ev <-
          performEventThreaded env (leftmost [notify_ev, notification_b <@ failed_tick_ev]) $
            tryAny . liftIO . sendNotification opts device
        failed_b <- hold False (isLeft <$> result_ev)
        failed_tick_ev <- gate failed_b <$> tickEvent 60
    pass

sendNotification :: Wreq.Options -> Text -> Notification -> IO ()
sendNotification opts device =
  void
    . postWith opts [i|https://home.maralorn.de/api/services/notify/mobile_app_#{device}|]
    . encode
