module StatusScript.Modules.Ping (ping') where

import Data.String.Interpolate (i)
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import Shh ((&>))
import Shh qualified
import StatusScript.CommandUtil
import StatusScript.Env
import StatusScript.ReflexUtil
import StatusScript.Warnings

hosts :: [Text]
hosts = ["hera", "athene"]

Shh.load Shh.Absolute ["ping"]

missingExecutables :: IO [FilePath]
ping' :: MonadHeadlessApp t m => Env -> m (Dynamic t [Warning])
ping' = \env -> do
  reportMissing missingExecutables
  ev <- flexiblePoll env fetchPingResults
  holdDyn [] ev
 where
  fetchPingResults :: IO ([Warning], Int)
  fetchPingResults = do
    unreachable_hosts <- flip filterM hosts \host ->
      isLeft <$> (Shh.tryFailure do (ping "-c" "1" (toString host)) &> Shh.devNull)
    let warnings = ffor unreachable_hosts \host ->
          MkWarning
            { description = [[i|No tunnel to #{host}|]]
            , heading = "Ping"
            , barDisplay = Count
            , group = toEnum 983387
            , subgroup = Nothing
            }
        pollInterval = if null warnings then 60_000_000 else 5_000_000 -- 60 seconds if no issues, 5 seconds if there are issues
    pure (warnings, pollInterval)
