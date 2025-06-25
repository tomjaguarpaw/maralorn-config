module StatusScript.Modules.RBW (rbwStatus) where

import Control.Exception.Safe (catchAny)
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import Shh (exe)
import StatusScript.Env
import StatusScript.ReflexUtil
import StatusScript.Warnings
import System.Which (which)

rbwStatus :: MonadHeadlessApp t m => Env -> m (Dynamic t [Warning])
rbwStatus env =
  liftIO (which "rbw") >>= \case
    Nothing -> pure (constDyn [])
    Just _ -> holdDyn [] =<< flexiblePoll env (checkRbw <&> mk_poll)
 where
  mk_poll :: [Warning] -> ([Warning], Int)
  mk_poll warnings = (warnings, if null warnings then 900_000_000 else 5_000_000) -- Poll every 15 minutes if no warnings, every 5 seconds if there are warnings

checkRbw :: IO [Warning]
checkRbw = catchAny (exe "rbw" "unlocked" >> pure []) (const (pure [rbwWarning]))

rbwWarning :: Warning
rbwWarning =
  MkWarning
    { description = ["Bitwarden vault is locked"]
    , heading = "Bitwarden"
    , barDisplay = Count
    , group = toEnum 0xf099d -- nf-md-shield_lock
    , subgroup = Nothing
    }
