module Habitica.Systemd (loadCredential) where

import Data.Text qualified as Text
import Relude
import System.Environment qualified as Environment

{- | Read a secret systemd passed via @LoadCredential=@. Fails when the process
was not started by such a unit.
-}
loadCredential ∷ String → IO Text
loadCredential name = do
  directory ← Environment.getEnv "CREDENTIALS_DIRECTORY"
  Text.strip . decodeUtf8 <$> readFileBS (directory <> "/" <> name)
