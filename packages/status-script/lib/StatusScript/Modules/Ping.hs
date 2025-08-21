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

data IP = V4 | V6

hosts :: [(Text, Maybe IP)]
hosts = [("hera", Nothing), ("hera.maralorn.de", Just V4), ("hera.maralorn.de", Just V6), ("athene", Nothing)]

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
    unreachable_hosts <- flip filterM hosts \(host, ip) ->
      isLeft <$> Shh.tryFailure (ping (["-c1", toString host] <> ip_opt ip) &> Shh.devNull)
    let warnings = ffor unreachable_hosts \(host, ip) ->
          MkWarning
            { description = [[i|No connection to #{host}#{show_ip ip}|]]
            , heading = "Ping"
            , barDisplay = Count
            , group = toEnum 983387
            , subgroup = Nothing
            }
        pollInterval = if null warnings then 60_000_000 else 5_000_000 -- 60 seconds if no issues, 5 seconds if there are issues
    pure (warnings, pollInterval)
  show_ip = \case
    Just V4 -> " via v4"
    Just V6 -> " via v6"
    Nothing -> ""
  ip_opt = \case
    Just V4 -> ["-4"]
    Just V6 -> ["-6"]
    Nothing -> []
