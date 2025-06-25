module StatusScript.Modules.Timer (timers) where

import Data.Aeson qualified as Aeson
import GHC.Generics (Generically (..))
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude hiding (catMaybes, mapMaybe)
import StatusScript.Env (Env (..))
import StatusScript.FileWatch qualified as FileWatch
import Witherable (catMaybes)

data Timer = MkTimer
  { name :: Text
  , at :: Int
  }
  deriving stock Generic
  deriving Aeson.FromJSON via (Generically Timer)
  deriving Aeson.ToJSON via (Generically Timer)

timers :: MonadHeadlessApp t m => Env -> m (Event t [Timer])
timers = \env ->
  FileWatch.watchFileContents env env.homeDir ".timers"
    <&> ( updated
            >>> catMaybes
            >>> fmap encodeUtf8
            >>> mapMaybe Aeson.decode'
        )
