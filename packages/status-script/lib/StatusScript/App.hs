module StatusScript.App (publishSockets, notify) where

import Control.Concurrent.Async qualified as Async
import Control.Concurrent.STM qualified as STM
import Control.Exception.Safe (catchAny, throw)
import Data.String.Interpolate (i)
import Data.Time.Clock.POSIX qualified as Time
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp, runHeadlessApp)
import Relude
import Say (sayErr)
import Shh (ExecReference (Absolute), load)
import StatusScript.CommandUtil
import StatusScript.Env (Env (..))
import StatusScript.Mode
import StatusScript.Mode qualified as Mode
import StatusScript.Modules.Agents qualified as Agents
import StatusScript.Modules.Audio qualified as Audio
import StatusScript.Modules.Calendar qualified as Calendar
import StatusScript.Modules.DayPlan qualified as DayPlan
import StatusScript.Modules.GitHub qualified as GitHub
import StatusScript.Modules.Habitica qualified as Habitica
import StatusScript.Modules.IdleState qualified as IdleState
import StatusScript.Modules.Klog qualified as Klog
import StatusScript.Modules.Mail (delayWarnings)
import StatusScript.Modules.Mail qualified as Mail
import StatusScript.Modules.Mako
import StatusScript.Modules.Network qualified as Network
import StatusScript.Modules.Niri (niriWorkspaces)
import StatusScript.Modules.Ping
import StatusScript.Modules.Player qualified as Player
import StatusScript.Modules.PrometheusAlerts qualified as PrometheusAlerts
import StatusScript.Modules.RBW qualified as RBW
import StatusScript.Modules.Timer qualified as Timer
import StatusScript.Modules.Vikunja
import StatusScript.Notify (notifyHomeAssistant)
import StatusScript.PublishSocket
import StatusScript.Warnings
import System.Environment qualified as Env
import System.FSNotify qualified as Notify

Shh.load Shh.Absolute ["mkdir"]

missingExecutables ∷ IO [FilePath]
runWithEnv ∷ (Env → ∀ m t. MonadHeadlessApp t m ⇒ m ()) → IO ()
runWithEnv w = Notify.withManager \watch_manager → do
  homeDir ← Env.getEnv "HOME"
  job_queue ← STM.newTQueueIO
  let env =
        MkEnv
          { homeDir
          , fork = curry (STM.writeTQueue job_queue >>> atomically)
          , watch_manager
          }
  runHeadlessApp $ do
    w env
    (end_event, trigger) ← newTriggerEvent
    let run_job_queue = do
          (job_name, job) ← atomically $ STM.readTQueue job_queue
          Async.concurrently_ run_job_queue $
            catchAny job \e → do
              sayErr [i|In async job "#{job_name}" error: #{e}|]
              throw e
    void $ liftIO $ Async.async $ catchAny run_job_queue \_ → trigger ()
    pure end_event
  sayErr "Exiting because of previous errors."
  exitFailure

warnings ∷ MonadHeadlessApp t m ⇒ Env → m (Dynamic t [Warning])
warnings env = do
  modes ← Mode.getModes env
  let mode = fst <$> modes
  ping_dyn ← ping' env
  mails_dyn ← Mail.mail env modes
  notification_dyn ← notifications env mode
  klog_dyn ← Klog.warnings env modes

  gh_runs_dyn ← GitHub.runs env modes
  gh_reviews_dyn ← GitHub.reviews env modes
  gh_discuss_dyn ← GitHub.discussIssues env modes
  gh_issues_dyn ← GitHub.graphqlIssues env modes
  prometheus_alerts_dyn ← PrometheusAlerts.prometheusAlerts env mode
  rbw_dyn ← RBW.rbwStatus env
  throttled_mails_dyn ← delayWarnings mode (gh_discuss_dyn <> mails_dyn)
  throttled_reviews_dyn ← delayWarnings mode gh_reviews_dyn
  task_dyn ← tasks env modes gh_issues_dyn
  pure . fmap concat . sequence $
    [ modeWarnings <$> modes
    , rbw_dyn
    , ping_dyn
    , notification_dyn
    , prometheus_alerts_dyn
    , throttled_reviews_dyn
    , throttled_mails_dyn
    , gh_runs_dyn
    , task_dyn
    , klog_dyn
    ]

prepareSocketsDir ∷ MonadIO m ⇒ m ()
prepareSocketsDir = do
  reportMissing missingExecutables
  liftIO $ mkdir "-p" socketsDir

uptime ∷ (Reflex t, MonadIO m) ⇒ m (Dynamic t Int)
uptime = liftIO $ constDyn . round <$> Time.getPOSIXTime

notify ∷ IO ()
notify = runWithEnv \env → notifyHomeAssistant env =<< warnings env

publishSockets ∷ IO ()
publishSockets = runWithEnv \env → do
  prepareSocketsDir
  publishJson' env "uptime" =<< uptime
  agents_dyn ← Agents.agentStatuses env
  agent_states_dyn ← holdUniqDyn (Agents.agentStateMap <$> agents_dyn)
  (niri_dyn, window_pids_dyn) ← niriWorkspaces env agent_states_dyn
  warnings_dyn ← (<> (snd <$> niri_dyn)) <$> warnings env
  publishJson' env "warnings" (warningSections <$> warnings_dyn)
  publishJson' env "warninggroups" (warningGroups <$> warnings_dyn)
  publishJson env "players" =<< Player.playerModule env
  publishJson env "calendar" =<< Calendar.calendar env
  publishJson env "dayplan" =<< DayPlan.dayPlan env
  publishJson' env "habitica" =<< Habitica.habiticaState env
  publishJson' env "idle_state" =<< IdleState.idleState env
  publishJson env "timers" =<< Timer.timers env
  publishJson env "networks" =<< Network.networkState env
  publishJson env "audio" =<< Audio.audioInfos =<< Audio.audioUpdateEvent env
  publishJson' env "workspaces" (fst <$> niri_dyn)
  publishJson' env "agents" =<< Agents.agentOverview env agents_dyn window_pids_dyn
