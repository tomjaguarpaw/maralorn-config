module StatusScript.Modules.GitHub (runs, reviews) where

import Control.Exception.Safe (throwIO)
import Data.ByteString.Char8 qualified as Bytestring
import Data.Map.Strict qualified as M
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, formatTime, getCurrentTime, nominalDay)
import Data.Time.Clock (addUTCTime)
import Data.Time.Format (defaultTimeLocale)
import GitHub
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Reflex.Network (networkView)
import Relude
import StatusScript.CommandUtil
import StatusScript.Env
import StatusScript.Mode
import StatusScript.ReflexUtil
import StatusScript.Warnings

data IsActive = IsActive

repos :: [(Text, Text)]
repos = [("heilmannsoftware", "connect")]

user :: Text
user = "maralorn"

reviews :: MonadHeadlessApp t m => Env -> Dynamic t Modes -> m (Dynamic t [Warning])
reviews = mkFetch fetchReviewRequests

runs :: MonadHeadlessApp t m => Env -> Dynamic t Modes -> m (Dynamic t [Warning])
runs = mkFetch fetchRuns

mkFetch :: MonadHeadlessApp t m => (Auth -> IO ([a], Maybe b)) -> Env -> Dynamic t Modes -> m (Dynamic t [a])
mkFetch fetch env mode_dyn = do
  token <- liftIO getToken
  active_dyn <- holdUniqDyn $ uncurry active_mode <$> mode_dyn
  ed <- networkView $ ffor active_dyn \case
    True -> holdDyn [] =<< flexiblePoll env (retryIndefinite 60 $ fetch token <&> mk_poll)
    False -> pure (constDyn [])
  join <$> holdDyn (constDyn []) ed
 where
  active_mode :: Mode -> WorkMode -> Bool
  active_mode = \cases
    DND _ -> False
    _ Holiday -> False
    Normal _ -> True
    Sort _ -> True
  mk_poll :: (a, Maybe b) -> (a, Int)
  mk_poll = second (maybe 300_000_000 (const 60_000_000))

fetchReviewRequests :: Auth -> IO ([Warning], Maybe IsActive)
fetchReviewRequests token = do
  req_res <-
    unpackError =<< github token (searchIssuesR "is:pr state:open user-review-requested:@me org:heilmannsoftware" FetchAll)
  pure
    ( ffor (toList req_res.searchResultResults) mkReviewWarning
    , if req_res.searchResultTotalCount > 0 then Just IsActive else Nothing
    )

mkReviewWarning :: Issue -> Warning
mkReviewWarning issue =
  MkWarning
    { description = [[i|@#{userName}: #{title}|]]
    , heading = "HS Review"
    , barDisplay = Count
    , group = toEnum 0xf10ca -- nf-md-account_tie_outline
    , subgroup = Nothing
    }
 where
  title = issue.issueTitle
  userName = untagName issue.issueUser.simpleUserLogin

mkRunWarnings :: UTCTime -> [(WorkflowRun, [Job])] -> ([Warning], Maybe IsActive)
mkRunWarnings time =
  toList
    >>> fmap (\t@(r, _) -> (r.workflowRunHeadBranch, t))
    >>> M.fromListWith (\a@(ra, _) b@(rb, _) -> if ra.workflowRunCreatedAt >= rb.workflowRunCreatedAt then a else b)
    >>> toList
    >>> fmapMaybe (runToWarning time)
    >>> unzip
    >>> second (getFirst . foldMap First)

runToWarning :: UTCTime -> (WorkflowRun, [Job]) -> Maybe (Warning, Maybe IsActive)
runToWarning time (wfRun, wfJobs) = case status of
  "success" | diffUTCTime time wfRun.workflowRunUpdatedAt > 600 -> Nothing
  _ ->
    Just
      ( MkWarning
          { description =
              [ wfRun.workflowRunHeadBranch
                  <> " "
                  <> (if isNothing subgroup then status <> " " else "")
                  <> printDuration
                    ( diffUTCTime
                        (if isJust wfRun.workflowRunConclusion then wfRun.workflowRunUpdatedAt else time)
                        wfRun.workflowRunStartedAt
                    )
                  <> (if null step_msgs then "" else " (" <> Text.intercalate ", " step_msgs <> ")")
              ]
          , heading = "GitHub Actions"
          , barDisplay = if status == "failure" && diffUTCTime time wfRun.workflowRunUpdatedAt < 3600 then Count else None
          , group = toEnum 0xeaff -- nf-cod-github_action
          , subgroup
          }
      , case status of
          "in_progress" -> Just IsActive
          "queued" -> Just IsActive
          "pending" -> Just IsActive
          _ -> Nothing
      )
 where
  steps = foldMap ((.jobSteps) >>> toList) wfJobs
  runningSteps =
    filter (\s -> s.jobStepStatus == "in_progress") steps <&> \step ->
      untagName step.jobStepName
        <> " running"
        <> maybe "" ((" for " <>) . printDuration . diffUTCTime time) step.jobStepStartedAt
  failedSteps =
    filter (\s -> s.jobStepConclusion == Just "failure") steps <&> \step ->
      (untagName step.jobStepName <> " failed")
  step_msgs = failedSteps <> runningSteps
  status = fromMaybe wfRun.workflowRunStatus wfRun.workflowRunConclusion
  subgroup = case status of
    "in_progress" -> Just (toEnum 0xf051f) -- nf-md-timer_send
    "success" -> Just (toEnum 0xf0e1e) -- nf-md-check_bold
    "failure" -> Just (toEnum 0xe654) -- nf-seti-error
    "queued" -> Just (toEnum 0xf1571) -- nf-md-human_queue
    "pending" -> Just (toEnum 0xf051f) -- nf-md-timer_sand
    "cancelled" -> Just (toEnum 0xf073a) -- nf-md-cancel
    _ -> Nothing

printDuration :: NominalDiffTime -> Text
printDuration diff
  | diff < hour = p "%Mm"
  | diff < day = p "%Hh%Mm"
  | otherwise = p "%dd%Hh%Mm"
 where
  p x = toText $ formatTime defaultTimeLocale x diff

minute, hour, day :: NominalDiffTime
minute = 60
hour = 60 * minute
day = 24 * hour

getToken :: IO Auth
getToken = OAuth . Bytestring.strip <$> readFileBS "/run/agenix/github-read-workflow-token"

fetchRuns :: Auth -> IO ([Warning], Maybe IsActive)
fetchRuns token = do
  yesterday <- addUTCTime (-nominalDay) <$> getCurrentTime
  response <- forM repos \(owner, repo) -> retryTimeout 10 30 $ do
    response <-
      fmap (toList . (.withTotalCountItems)) $
        unpackError
          =<< github
            token
            ( workflowRunsR
                (mkName Proxy owner)
                (mkName Proxy repo)
                ( optionsWorkflowRunActor user
                    <> optionsWorkflowRunCreated [i|>=#{formatTime defaultTimeLocale "%F" yesterday}|]
                )
                FetchAll
            )
    if null response
      then pure []
      else do
        branches <-
          fmap (fmap (.branchName) . toList) $
            unpackError
              =<< github
                token
                ( branchesForR
                    (mkName Proxy owner)
                    (mkName Proxy repo)
                    FetchAll
                )
        forM (filter (\r -> r.workflowRunHeadBranch `elem` branches) response) $ \r ->
          fmap ((r,) . toList . (.withTotalCountItems)) . unpackError
            =<< github
              token
              ( jobsForWorkflowRunR
                  (mkName Proxy owner)
                  (mkName Proxy repo)
                  r.workflowRunWorkflowRunId
                  FetchAll
              )
  time <- liftIO getCurrentTime
  pure $ mkRunWarnings time . fold . catMaybes $ response

unpackError :: Either Error a -> IO a
unpackError = either throwIO pure
