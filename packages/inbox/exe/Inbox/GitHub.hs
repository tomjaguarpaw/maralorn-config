-- | The state of GitHub issues and pull requests that notification mails are about, read with
--   the read-only token.
module Inbox.GitHub (Ref, Status (..), githubRef, issueRef, refUrl, fetchStatus, statusRows) where

import Control.Exception (try)
import Data.Aeson (Value, eitherDecode', object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.List (lookup)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Inbox (typstLiteral)
import Network.HTTP.Client (HttpException)
import Network.Wreq qualified as Wreq
import Optics (lensVL, (.~), (^.))
import Relude
import StatusScript.DayPlan.Syntax (IssueRef (..))

-- | Whether a GitHub thread is an issue or a pull request.
data Kind = Issue | PullRequest
  deriving stock (Eq, Show)

-- | A GitHub issue or pull request, as named by the Message-IDs of its notification mails.
data Ref = MkRef
  { owner ∷ Text
  , repo ∷ Text
  , kind ∷ Kind
  , number ∷ Int
  }
  deriving stock (Eq, Show)

-- | The issue a reference names; 'Nothing' for a pull request.
issueRef ∷ Ref → Maybe IssueRef
issueRef MkRef{owner, repo, kind, number} = guard (kind == Issue) $> MkIssueRef{owner, repo, number}

-- | The current state of an issue or pull request. Enum fields hold GitHub's GraphQL
--   values as GitHub spells them, e.g. @OPEN@.
data Status = MkStatus
  { title ∷ Text
  -- ^ The title of the issue or pull request.
  , state ∷ Text
  -- ^ @OPEN@, @CLOSED@ or @MERGED@.
  , reason ∷ Maybe Text
  -- ^ An issue's @stateReason@, e.g. @NOT_PLANNED@; 'Nothing' for pull requests.
  , draft ∷ Bool
  -- ^ A draft pull request.
  , review ∷ Maybe Text
  -- ^ A pull request's @reviewDecision@, e.g. @CHANGES_REQUESTED@; 'Nothing' when none is required.
  , checks ∷ Maybe Text
  -- ^ The check rollup of a pull request's last commit, e.g. @FAILURE@; 'Nothing' without checks.
  , assignees ∷ [Text]
  -- ^ The GitHub logins of the assignees.
  , labels ∷ [Text]
  -- ^ The names of the labels, in GitHub's order.
  }
  deriving stock (Eq, Show)

-- | The issue or pull request a GitHub notification's Message-ID (angle brackets included) is about.
githubRef ∷ Text → Maybe Ref
githubRef messageId = do
  path ← Text.stripSuffix "@github.com>" =<< Text.stripPrefix "<" (Text.strip messageId)
  case Text.splitOn "/" path of
    owner : repo : segment : number : _
      | Just kind ← lookup segment [("pull", PullRequest), ("issues", Issue)]
      , Just n ← readMaybe (toString number) →
          Just MkRef{owner, repo, kind, number = n}
    _ → Nothing

-- | The issue's or pull request's page on github.com.
refUrl ∷ Ref → Text
refUrl ref = "https://github.com/" <> ref.owner <> "/" <> ref.repo <> "/" <> segment <> "/" <> show ref.number
 where
  segment = case ref.kind of
    Issue → "issues"
    PullRequest → "pull"

-- | The current state from the GitHub API; 'Nothing' when GitHub cannot be asked or does not know it.
fetchStatus ∷ Ref → IO (Maybe Status)
fetchStatus ref = do
  token ← Text.strip . decodeUtf8 <$> readFileBS "/run/agenix/github-read-workflow-token"
  let opts =
        Wreq.defaults
          & lensVL (Wreq.header "Authorization") .~ [[i|Bearer #{token}|]]
          & lensVL (Wreq.header "User-Agent") .~ ["inbox"]
      request =
        object
          [ "query" .= statusQuery
          , "variables" .= object ["owner" .= ref.owner, "name" .= ref.repo, "number" .= ref.number]
          ]
  response ← try @HttpException (Wreq.postWith opts "https://api.github.com/graphql" request)
  pure case response of
    Left _ → Nothing
    Right r → rightToMaybe (parseEither parseStatus =<< eitherDecode' (r ^. lensVL Wreq.responseBody))

statusQuery ∷ Text
statusQuery =
  "query($owner: String!, $name: String!, $number: Int!) { repository(owner: $owner, name: $name) { issueOrPullRequest(number: $number) { ... on Issue { title state stateReason assignees(first: 10) { nodes { login } } labels(first: 20) { nodes { name } } } ... on PullRequest { title state isDraft reviewDecision assignees(first: 10) { nodes { login } } labels(first: 20) { nodes { name } } commits(last: 1) { nodes { commit { statusCheckRollup { state } } } } } } } }"

-- | Read the answer to 'statusQuery'. Fails when GitHub returned no issue or pull request.
parseStatus ∷ Value → Parser Status
parseStatus = withObject "response" \response → do
  answer ← response .: "data"
  repository ← answer .: "repository"
  item ← repository .: "issueOrPullRequest"
  title ← item .: "title"
  itemState ← item .: "state"
  reason ← item .:? "stateReason"
  draft ← fromMaybe False <$> item .:? "isDraft"
  review ← item .:? "reviewDecision"
  assignees ← traverse (.: "login") =<< (.: "nodes") =<< item .: "assignees"
  labels ← traverse (.: "name") =<< (.: "nodes") =<< item .: "labels"
  commits ← item .:? "commits"
  checks ← case commits of
    Nothing → pure Nothing
    Just history → do
      nodes ← history .: "nodes"
      case nodes of
        [] → pure Nothing
        node : _ → do
          commit ← node .: "commit"
          rollup ← commit .:? "statusCheckRollup"
          traverse (.: "state") rollup
  pure MkStatus{title, state = itemState, reason, draft, review, checks, assignees, labels}

-- | Header-table rows for the issue or pull request: its name linked to its page, then its state
--   when known. Values are typst code.
statusRows ∷ Ref → Maybe Status → [(Text, Text)]
statusRows ref status =
  ( kindName
  , "link("
      <> typstLiteral (refUrl ref)
      <> ", "
      <> typstLiteral (ref.owner <> "/" <> ref.repo <> "#" <> show ref.number)
      <> ")"
  )
    : (second typstLiteral <$> foldMap details status)
 where
  kindName = case ref.kind of
    Issue → "Issue"
    PullRequest → "Pull Request"
  details s =
    [
      ( "Status"
      , Text.intercalate
          ", "
          ( [name s.state <> foldMap (\r → " (" <> name r <> ")") (guard (s.state == "CLOSED") *> s.reason)]
              <> ["Entwurf" | s.draft]
          )
      )
    ]
      <> [("CI", name c) | Just c ← [s.checks]]
      <> [("Review", name r) | Just r ← [s.review]]
      <> [("Zugewiesen", Text.intercalate ", " s.assignees) | not (null s.assignees)]
      <> [("Labels", Text.intercalate ", " s.labels) | not (null s.labels)]
  name value = fromMaybe value (lookup value names)
  names =
    [ ("OPEN", "offen")
    , ("CLOSED", "geschlossen")
    , ("MERGED", "gemergt")
    , ("COMPLETED", "erledigt")
    , ("NOT_PLANNED", "nicht geplant")
    , ("DUPLICATE", "Duplikat")
    , ("SUCCESS", "erfolgreich")
    , ("FAILURE", "fehlgeschlagen")
    , ("ERROR", "fehlgeschlagen")
    , ("PENDING", "läuft")
    , ("EXPECTED", "läuft")
    , ("APPROVED", "freigegeben")
    , ("CHANGES_REQUESTED", "Änderungen gewünscht")
    , ("REVIEW_REQUIRED", "ausstehend")
    ]
