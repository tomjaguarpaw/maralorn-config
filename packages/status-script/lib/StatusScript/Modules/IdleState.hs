module StatusScript.Modules.IdleState (idleState) where

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import GHC.Generics (Generically (..))
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude hiding (catMaybes, mapMaybe)
import Shh qualified
import StatusScript.CommandUtil qualified as CommandUtil
import StatusScript.Env (Env (..))
import StatusScript.FileWatch qualified as FileWatch
import StatusScript.ReflexUtil qualified as ReflexUtil
import Witherable (catMaybes)

Shh.load Shh.Absolute ["journalctl"]

missingExecutables :: IO [FilePath]

data IdleState = Off | Active | Idle Int
  deriving stock (Generic, Eq)
  deriving Aeson.FromJSON via (Generically IdleState)
  deriving Aeson.ToJSON via (Generically IdleState)

idleState :: MonadHeadlessApp t m => Env -> m (Dynamic t IdleState)
idleState = \env -> do
  CommandUtil.reportMissing missingExecutables
  service_running_dyn <-
    ( ReflexUtil.processLines env (journalctl "--user" "-n1" "-fu" "swayidle.service")
        <&> mapMaybe
          ( \case
              line | "Stopped" `BS.isInfixOf` line -> Just False
              line | "Started" `BS.isInfixOf` line -> Just True
              _ -> Nothing
          )
      )
      >>= holdDyn True
  file_dyn <-
    FileWatch.watchFileContents env env.homeDir ".idle_state"
      <&> ( updated
              >>> catMaybes
              >>> fmap encodeUtf8
              >>> mapMaybe Aeson.decode'
          )
      >>= holdDyn Active
  holdUniqDyn (liftA2 combine service_running_dyn file_dyn)

combine :: Bool -> IdleState -> IdleState
combine True x = x
combine False _ = Off
