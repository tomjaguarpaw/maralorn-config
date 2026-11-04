module StatusScript.Modules.DayPlan (dayPlan) where

import Data.String.Interpolate (i)
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Relude
import Say (sayErr)
import StatusScript.CommandUtil (retryIndefinite)
import StatusScript.DayPlan.Files (Config (..), readConfig)
import StatusScript.DayPlan.Live (Agenda, currentAgenda)
import StatusScript.Env (Env)
import StatusScript.FileWatch (watchDir)
import StatusScript.ReflexUtil (performEventThreaded, tickEvent)
import System.Directory (createDirectoryIfMissing)

-- | The current agenda, refreshed on every change in the day-plan folder and once a minute.
dayPlan ∷ MonadHeadlessApp t m ⇒ Env → m (Event t Agenda)
dayPlan env =
  liftIO readConfig >>= \case
    Nothing → do
      sayErr [i|No day-plan config found, disabling day plan support.|]
      pure never
    Just cfg → do
      liftIO (createDirectoryIfMissing True cfg.folder)
      pb ← getPostBuild
      tick ← tickEvent 60
      changed ← watchDir env cfg.folder False (const True)
      trigger ← throttle 1 (leftmost [pb, tick, void changed])
      performEventThreaded env trigger \() → retryIndefinite 60 (currentAgenda cfg)
