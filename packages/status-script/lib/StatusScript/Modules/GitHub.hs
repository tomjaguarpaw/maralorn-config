module StatusScript.Modules.GitHub
  ( runs
  , reviews
  , workingHours
  , reviewsWanted
  , reviewRequests
  , discussIssues
  , graphqlIssues
  , mkGraphQLIssueWarning
  , GraphQLIssue (..)
  , IssueStatus (..)
  , FoundIssue (..)
  , searchIssues
  , openIssueTitle
  , getToken
  )
where

import Control.Exception.Safe (throwIO)
import Data.Aeson (Value (..), eitherDecode, object, toJSON, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString.Char8 qualified as Bytestring
import Data.List (lookup)
import Data.List.Extra (notNull, nubSort)
import Data.Map.Strict qualified as M
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time
  ( DayOfWeek (..)
  , LocalTime (..)
  , NominalDiffTime
  , TimeOfDay (..)
  , UTCTime
  , ZonedTime (..)
  , dayOfWeek
  , diffUTCTime
  , formatTime
  , getCurrentTime
  , getZonedTime
  , nominalDay
  )
import Data.Time.Clock (addUTCTime)
import Data.Time.Format (defaultTimeLocale)
import GitHub
import Language.Haskell.TH (runIO, stringE)
import Language.Haskell.TH.Syntax (loc_filename, qLocation)
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), responseStatus)
import Network.HTTP.Types.Status (notFound404)
import Network.Wreq (defaults, header, postWith, responseBody)
import Optics
import Reflex
import Reflex.Host.Headless (MonadHeadlessApp)
import Reflex.Network (networkView)
import Relude
import StatusScript.CommandUtil
import StatusScript.DayPlan.Syntax (IssueRef (..))
import StatusScript.Env
import StatusScript.Mode
import StatusScript.ReflexUtil
import StatusScript.Warnings
import System.FilePath (takeDirectory, (</>))
import System.IO.Error (userError)

data IsActive = IsActive deriving (Show, Eq)

repos ∷ [(Text, Text)]
repos = [("heilmannsoftware", "connect")]

user ∷ Text
user = "maralorn"

-- | Whether it is a weekday afternoon, from 12:00 local time.
workingHours ∷ ZonedTime → Bool
workingHours zoned_time = case dayOfWeek d of
  Saturday → False
  Sunday → False
  _ → todHour t_of_day >= 12
 where
  LocalTime d t_of_day = zonedTimeToLocalTime zoned_time

-- | Whether review requests are wanted in the work mode, given whether it is 'workingHours':
--   always when working, during working hours when available, never on holiday.
reviewsWanted ∷ WorkMode → Bool → Bool
reviewsWanted = \case
  Holiday → const False
  Available → id
  Working → const True

reviews ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Modes → m (Dynamic t [Warning])
reviews = \env mode_dyn → do
  tick_ev ← tickEvent 60
  working_hours_dyn ← holdDyn False <=< performEvent $ tick_ev $> (workingHours <$> liftIO getZonedTime)
  active_dyn ← holdUniqDyn $ ffor2 mode_dyn working_hours_dyn \(mode, work_mode) hours →
    mode /= DND && reviewsWanted work_mode hours
  mkFetch fetchReviewRequests env active_dyn

discussIssues ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Modes → m (Dynamic t [Warning])
discussIssues = \env → mkFetch fetchDiscussIssues env . fmap working

runs ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Modes → m (Dynamic t [Warning])
runs = \env → do
  mkFetch fetchRuns env . fmap active_mode
 where
  active_mode ∷ Modes → Bool
  active_mode = \case
    (DND, _) → False
    (_, Holiday) → False
    _ → True

working ∷ Modes → Bool
working = has (_2 % #_Working)

-- Function to use with mkFetch (same pattern as reviews and runs)
graphqlIssues ∷ MonadHeadlessApp t m ⇒ Env → Dynamic t Modes → m (Dynamic t [GraphQLIssue])
graphqlIssues = \env → mkFetch fetchGraphQLIssues env . fmap working

mkFetch
  ∷ MonadHeadlessApp t m ⇒ (Auth → IO ([a], Maybe b)) → Env → Dynamic t Bool → m (Dynamic t [a])
mkFetch = mkFetchPoll (300_000_000, 60_000_000)

mkFetchPoll
  ∷ MonadHeadlessApp t m ⇒ (Int, Int) → (Auth → IO ([a], Maybe b)) → Env → Dynamic t Bool → m (Dynamic t [a])
mkFetchPoll (inactive_us, active_us) fetch env active_dyn = do
  token ← liftIO getToken
  ed ← networkView $ ffor active_dyn \case
    True → holdDyn [] =<< flexiblePoll env (retryIndefinite 60 $ fetch token <&> mk_poll)
    False → pure (constDyn [])
  join <$> holdDyn (constDyn []) ed
 where
  mk_poll ∷ (a, Maybe b) → (a, Int)
  mk_poll = second (maybe inactive_us (const active_us))

-- | The open pull requests in heilmannsoftware that ask maralorn for a review.
reviewRequests ∷ Auth → IO [Issue]
reviewRequests token =
  toList . (.searchResultResults)
    <$> (unpackError =<< github token (searchIssuesR "is:pr state:open user-review-requested:@me org:heilmannsoftware" FetchAll))

fetchReviewRequests ∷ Auth → IO ([Warning], Maybe IsActive)
fetchReviewRequests token = do
  requests ← reviewRequests token
  pure (mkReviewWarning <$> requests, guard (notNull requests) $> IsActive)

mkReviewWarning ∷ Issue → Warning
mkReviewWarning issue =
  MkWarning
    { description = [userName <> ": " <> issue.issueTitle]
    , heading = "HS Review"
    , barDisplay = Count
    , group = toEnum 0xf10ca -- nf-md-account_tie_outline
    , subgroup = Nothing
    }
 where
  userName = untagName issue.issueUser.simpleUserLogin

fetchDiscussIssues ∷ Auth → IO ([Warning], Maybe IsActive)
fetchDiscussIssues token = do
  res ←
    unpackError
      =<< github
        token
        (searchIssuesR "is:issue is:open assignee:@me org:heilmannsoftware label:discuss -label:top -label:deferred" FetchAll)
  pure
    ( ffor (toList res.searchResultResults) mkDiscussWarning
    , if res.searchResultTotalCount > 0 then Just IsActive else Nothing
    )

mkDiscussWarning ∷ Issue → Warning
mkDiscussWarning issue =
  MkWarning
    { description = ["#" <> show (unIssueNumber issue.issueNumber) <> ": " <> issue.issueTitle]
    , heading = "HS Discuss"
    , barDisplay = Count
    , group = toEnum 0xf086 -- nf-fa-comments
    , subgroup = Nothing
    }

mkRunWarnings ∷ UTCTime → [(WorkflowRun, [Job])] → ([Warning], Maybe IsActive)
mkRunWarnings time =
  toList
    >>> fmap (\t@(r, _) → (r.workflowRunHeadBranch, t))
    >>> M.fromListWith (\a@(ra, _) b@(rb, _) → if ra.workflowRunCreatedAt >= rb.workflowRunCreatedAt then a else b)
    >>> toList
    >>> fmapMaybe (runToWarning time)
    >>> unzip
    >>> second (getFirst . foldMap First)

runToWarning ∷ UTCTime → (WorkflowRun, [Job]) → Maybe (Warning, Maybe IsActive)
runToWarning time (wfRun, wfJobs) = case status of
  "success" | diffUTCTime time wfRun.workflowRunUpdatedAt > 600 → Nothing
  _ | notNull failedSteps && all (Text.isPrefixOf "Asserting that branch didn’t change") failedSteps → Nothing
  _ →
    Just
      ( MkWarning
          { description =
              ( wfRun.workflowRunHeadBranch
                  <> " "
                  <> (if isNothing subgroup then status <> " " else "")
                  <> printDuration
                    ( diffUTCTime
                        (if isJust wfRun.workflowRunConclusion then wfRun.workflowRunUpdatedAt else time)
                        wfRun.workflowRunStartedAt
                    )
              )
                : step_msgs
          , heading = "GitHub Actions"
          , barDisplay = if status == "failure" && diffUTCTime time wfRun.workflowRunUpdatedAt < 3600 then Count else None
          , group = toEnum 0xeaff -- nf-cod-github_action
          , subgroup
          }
      , case status of
          "in_progress" → Just IsActive
          "queued" → Just IsActive
          "pending" → Just IsActive
          _ → Nothing
      )
 where
  steps = foldMap ((.jobSteps) >>> toList) wfJobs
  runningSteps =
    filter (\s → s.jobStepStatus == "in_progress") steps <&> \step →
      untagName step.jobStepName
        <> " running"
        <> maybe "" ((" for " <>) . printDuration . diffUTCTime time) step.jobStepStartedAt
  failedSteps =
    filter (\s → s.jobStepConclusion == Just "failure") steps <&> \step →
      (untagName step.jobStepName <> " failed")
  step_msgs = nubSort (failedSteps <> runningSteps)
  status = fromMaybe wfRun.workflowRunStatus wfRun.workflowRunConclusion
  subgroup = case status of
    "in_progress" → Just (toEnum 0xf051f) -- nf-md-timer_send
    "success" → Just (toEnum 0xf0e1e) -- nf-md-check_bold
    "failure" → Just (toEnum 0xe654) -- nf-seti-error
    "queued" → Just (toEnum 0xf1571) -- nf-md-human_queue
    "pending" → Just (toEnum 0xf051f) -- nf-md-timer_sand
    "cancelled" → Just (toEnum 0xf073a) -- nf-md-cancel
    _ → Nothing

printDuration ∷ NominalDiffTime → Text
printDuration diff
  | diff < hour = p "%Mm"
  | diff < day = p "%Hh%Mm"
  | otherwise = p "%dd%Hh%Mm"
 where
  p x = toText $ formatTime defaultTimeLocale x diff

minute, hour, day ∷ NominalDiffTime
minute = 60
hour = 60 * minute
day = 24 * hour

getToken ∷ IO Auth
getToken = OAuth . Bytestring.strip <$> readFileBS "/run/agenix/github-read-workflow-token"

fetchRuns ∷ Auth → IO ([Warning], Maybe IsActive)
fetchRuns token = do
  yesterday ← addUTCTime (-nominalDay) <$> getCurrentTime
  response ← forM repos \(owner, repo) → retryTimeout 10 30 $ do
    response ←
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
        branches ←
          fmap (fmap (.branchName) . toList) $
            unpackError
              =<< github
                token
                ( branchesForR
                    (mkName Proxy owner)
                    (mkName Proxy repo)
                    FetchAll
                )
        forM (filter (\r → r.workflowRunHeadBranch `elem` branches) response) $ \r →
          fmap ((r,) . toList . (.withTotalCountItems)) . unpackError
            =<< github
              token
              ( jobsForWorkflowRunR
                  (mkName Proxy owner)
                  (mkName Proxy repo)
                  r.workflowRunWorkflowRunId
                  FetchAll
              )
  time ← liftIO getCurrentTime
  pure $ mkRunWarnings time . fold . catMaybes $ response

unpackError ∷ Either Error a → IO a
unpackError = either throwIO pure

data IssueStatus = ToDo | InProgress
  deriving (Show, Eq)

data GraphQLIssue = GraphQLIssue
  { number ∷ Int
  , title ∷ Text
  , repo ∷ Text
  , status ∷ IssueStatus -- Status from project 17 (mandatory)
  }
  deriving Show

-- | An open issue found by a search, with its Status field value in every project it is on.
data FoundIssue = MkFoundIssue
  { ref ∷ IssueRef
  , title ∷ Text
  , statuses ∷ [(Int, Text)]
  -- ^ (project number, Status field value)
  }
  deriving Show

fetchGraphQLIssues ∷ Auth → IO ([GraphQLIssue], Maybe IsActive)
fetchGraphQLIssues token = do
  found ←
    searchIssues
      token
      "is:issue is:open assignee:maralorn org:heilmannsoftware project:heilmannsoftware/17 sort:updated-desc"
  let issues = flip fmapMaybe found \issue → do
        status ← lookup 17 issue.statuses >>= parseIssueStatus
        pure GraphQLIssue{number = issue.ref.number, title = issue.title, repo = issue.ref.repo, status}
  pure (issues, if null issues then Nothing else Just IsActive)

graphQLQuery ∷ Text
graphQLQuery =
  $( do
       loc ← qLocation
       let sourceDir = takeDirectory (loc_filename loc)
           queryFile = sourceDir </> "github-query.graphql"
       content ← runIO (readFileBS queryFile)
       stringE (toString (decodeUtf8 @Text content))
   )

-- | Searches issues with GitHub search syntax; returns the first 100 results.
searchIssues ∷ Auth → Text → IO [FoundIssue]
searchIssues auth search = do
  let authHeaderValue = case auth of
        OAuth token → encodeUtf8 "Bearer " <> token
        _ → error "Unsupported auth type for GraphQL query"
      opts =
        defaults
          & lensVL (header "Authorization") .~ [authHeaderValue]
          & lensVL (header "User-Agent") .~ ["status-script"]
          & lensVL (header "Content-Type") .~ ["application/json"]
      body = object ["query" .= graphQLQuery, "variables" .= object ["search" .= search]]
  response ← postWith opts "https://api.github.com/graphql" (toJSON body)
  either (throwIO . userError . ("GraphQL response: " <>)) pure $
    eitherDecode (response ^. lensVL responseBody) >>= parseSearchResponse

parseSearchResponse ∷ Value → Either String [FoundIssue]
parseSearchResponse = parseEither $ withObject "response" \obj → do
  data_ ← obj .: "data"
  search ← data_ .: "search"
  nodes ← search .: "nodes"
  traverse parseFoundIssue nodes

parseFoundIssue ∷ Value → Parser FoundIssue
parseFoundIssue = withObject "issue" \obj → do
  number ← obj .: "number"
  title ← obj .: "title"
  repository ← obj .: "repository"
  repo ← repository .: "name"
  owner ← (.: "login") =<< repository .: "owner"
  projectItems ← obj .: "projectItems"
  items ← projectItems .: "nodes"
  statuses ← catMaybes <$> traverse parseProjectStatus items
  pure MkFoundIssue{ref = MkIssueRef{owner, repo, number}, title, statuses}

parseProjectStatus ∷ Value → Parser (Maybe (Int, Text))
parseProjectStatus = withObject "projectItem" \item → do
  project ← item .: "project"
  projectNumber ← project .: "number"
  fieldValue ← item .:? "fieldValueByName"
  name ← traverse (withObject "fieldValue" (.:? "name")) fieldValue
  pure $ (projectNumber,) <$> join name

-- | The title of the issue, or Nothing once it is closed or does not exist.
openIssueTitle ∷ Auth → IssueRef → IO (Maybe Text)
openIssueTitle auth MkIssueRef{owner, repo, number} = do
  github auth (issueR (mkName Proxy owner) (mkName Proxy repo) (IssueNumber number)) >>= \case
    Left (HTTPError (HttpExceptionRequest _ (StatusCodeException response _)))
      | responseStatus response == notFound404 → pure Nothing
    Left err → throwIO err
    Right issue → pure $ if issue.issueState == StateOpen then Just issue.issueTitle else Nothing

-- Parse text status into IssueStatus
parseIssueStatus ∷ Text → Maybe IssueStatus
parseIssueStatus = \case
  "ToDo" → Just ToDo
  "In Progress" → Just InProgress
  _ → Nothing

-- Convert GraphQL issue to Warning (customize as needed)
mkGraphQLIssueWarning ∷ GraphQLIssue → Warning
mkGraphQLIssueWarning issue =
  MkWarning
    { description = [issue.repo <> "#" <> show issue.number <> ": " <> issue.title]
    , heading = "GitHub Issues"
    , barDisplay = if issue.status == InProgress then Text issue.title else None
    , group = toEnum 0xf09b -- nf-fa-github
    , subgroup = Nothing
    }
