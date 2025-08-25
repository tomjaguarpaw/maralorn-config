module StatusScript.Modules.Mako (notifications) where

import Data.ByteString.Lazy qualified as Lazy
import Data.Text qualified as Text
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude hiding (get)
import Shh (captureTrim, (|>))
import Shh qualified
import StatusScript.CommandUtil
import StatusScript.CommandUtil qualified as CommandUtil
import StatusScript.Env (Env (..))
import StatusScript.Mode
import StatusScript.ReflexUtil qualified as ReflexUtil
import StatusScript.Warnings
import System.Which (which)

Shh.load Shh.Absolute ["makoctl"]

missingExecutables :: IO [FilePath]
notifications :: MonadHeadlessApp t m => Env -> Dynamic t Mode -> m (Dynamic t [Warning])
notifications = \env mode -> do
  CommandUtil.reportMissing missingExecutables

  ev <-
    liftIO (which "makoctl") >>= \case
      Nothing -> pure never
      Just _ -> ReflexUtil.flexiblePoll env $ do
        wrngs <- parseNotifications <$> retryIndefinite 5 (makoctl "list" |> captureTrim)
        pure (wrngs, if null wrngs then 30_000_000 else 2_000_000)
  warning_dyn <- holdDyn [] ev
  pure $
    zipDynWith
      ( \case
          DND -> const []
          _ -> id
      )
      mode
      warning_dyn

parseNotifications :: Lazy.ByteString -> [Warning]
parseNotifications = decodeUtf8 >>> lines >>> filter (Text.isPrefixOf "Notification") >>> fmap (const warning)

warning :: Warning
warning =
  MkWarning
    { group = toEnum 985604
    , heading = "Benachrichtigungen"
    , subgroup = Nothing
    , barDisplay = Count
    , description = []
    }
