{-# LANGUAGE ExtendedDefaultRules #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

import Control.Concurrent (threadDelay)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Relude
import Shh
import System.Directory (getSymbolicLinkTarget)
import Prelude ()

default (Text)

osRelease :: Text
osRelease = "OS_RELEASE"

main = do
  [file_name] <- getArgs
  hostname <- Text.strip . decodeUtf8 <$> readFileBS "/etc/hostname"
  upstream_version <-
    fmap decodeUtf8 $
      exe
        [ "nix" :: String
        , "eval"
        , "--raw"
        , [i|git+https://code.maralorn.de/maralorn/config.git\#nixosConfigurations.#{hostname}.config.system.nixos.version|]
        ]
        |> captureTrim
  current_kernel <- kernelVersion "current"
  booted_kernel <- kernelVersion "booted"
  let nixos_current = osRelease >= upstream_version
      kernel_current = booted_kernel >= current_kernel
  writeFile
    file_name
    [i|nixos_version_current #{if nixos_current then "1" else "0"}\nkernel_version_current #{if kernel_current then "1" else "0"}\n|]
  threadDelay $ 60 * 1000000 * if nixos_current && kernel_current then 60 else 1
  main

kernelVersion :: Text -> IO Text
kernelVersion system =
  Text.takeWhile ('/' /=)
    . snd
    . Text.breakOn "linux-"
    . toText
    <$> getSymbolicLinkTarget [i|/run/#{system}-system/kernel|]
