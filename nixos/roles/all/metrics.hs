{-# LANGUAGE BlockArguments #-}
{-# LANGUAGE ExtendedDefaultRules #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# OPTIONS_GHC -Wall #-}

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently_)
import Control.Exception.Safe (catchAny)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Relude
import Shh
import System.Directory (getSymbolicLinkTarget)
import System.Metrics.Prometheus.Concurrent.RegistryT (registerGauge, runRegistryT, sample)
import System.Metrics.Prometheus.Http.Scrape (serveMetrics)
import System.Metrics.Prometheus.Metric.Gauge (Gauge)
import System.Metrics.Prometheus.Metric.Gauge qualified as Gauge
import Prelude ()

default (Text)

osRelease :: Text
osRelease = "OS_RELEASE"

data Metrics = MkMetrics
  { nixos_version_current :: Gauge
  , kernel_version_current :: Gauge
  }

main :: IO ()
main = do
  hostname <- Text.strip . decodeUtf8 <$> readFileBS "/etc/hostname"
  booted_kernel <- kernelVersion "booted"
  (metrics, getter) <-
    runRegistryT $
      (,)
        <$> (MkMetrics <$> registerGauge "nixos_version_current" mempty <*> registerGauge "kernel_version_current" mempty)
        <*> sample
  let drv_url = [i|git+https://code.maralorn.de/maralorn/config.git\#nixosConfigurations.#{hostname}.config.system.nixos.version|]
  concurrently_ (serveMetrics 9077 ["metrics"] getter) $ forever do
    delay <-
      catchAny
        do
          upstream_version <- fmap decodeUtf8 $ exe ["nix" :: String, "eval", "--raw", drv_url] |> captureTrim
          current_kernel <- kernelVersion "current"
          let nixos_current = osRelease >= upstream_version
              kernel_current = booted_kernel >= current_kernel
          setBooleanGauge nixos_current metrics.nixos_version_current
          setBooleanGauge kernel_current metrics.kernel_version_current
          pure $ if nixos_current && kernel_current then 60 else 5
        (const $ pure 5)
    threadDelay $ 60 * 1000000 * delay

setBooleanGauge :: Bool -> Gauge -> IO ()
setBooleanGauge b = Gauge.set (if b then 1 else 0)

kernelVersion :: Text -> IO Text
kernelVersion system =
  Text.takeWhile ('/' /=)
    . snd
    . Text.breakOn "linux-"
    . toText
    <$> getSymbolicLinkTarget [i|/run/#{system}-system/kernel|]
