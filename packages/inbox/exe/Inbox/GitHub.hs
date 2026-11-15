-- | The state of GitHub issues and pull requests that notification mails are about, read with
--   the read-only token.
module Inbox.GitHub (Ref, Status (..), githubRef, urlRef, refUrl, fetchStatus, statusRows) where

import Control.Exception (try)
import Data.Aeson (Key, Object, Value, eitherDecode', object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.List (lookup)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Inbox (typstLiteral)
import Network.HTTP.Client (HttpException)
import Network.Wreq qualified as Wreq
import Optics (lensVL, (.~), (^.))
import Relude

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
githubRef messageId = pathRef =<< Text.stripSuffix "@github.com>" =<< Text.stripPrefix "<" (Text.strip messageId)

-- | The pull request a github.com page URL names, e.g. @https://github.com/o/r/pull/1@.
urlRef ∷ Text → Maybe Ref
urlRef url = pathRef =<< Text.stripPrefix "https://github.com/" url

-- | The issue or pull request a path like @owner/repo/pull/7@ names.
pathRef ∷ Text → Maybe Ref
pathRef path = case Text.splitOn "/" path of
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
fetchStatus ref = askGitHub statusQuery ref (answer "issueOrPullRequest" statusOf)

-- | Send a GraphQL query about the issue or pull request and parse the answer; 'Nothing' when
--   GitHub cannot be asked or the answer does not parse.
askGitHub ∷ Text → Ref → (Value → Parser a) → IO (Maybe a)
askGitHub query ref parse = do
  token ← Text.strip . decodeUtf8 <$> readFileBS "/run/agenix/github-read-workflow-token"
  let opts =
        Wreq.defaults
          & lensVL (Wreq.header "Authorization") .~ [[i|Bearer #{token}|]]
          & lensVL (Wreq.header "User-Agent") .~ ["inbox"]
      request =
        object
          [ "query" .= query
          , "variables" .= object ["owner" .= ref.owner, "name" .= ref.repo, "number" .= ref.number]
          ]
  response ← try @HttpException (Wreq.postWith opts "https://api.github.com/graphql" request)
  pure case response of
    Left _ → Nothing
    Right r → rightToMaybe (parseEither parse =<< eitherDecode' (r ^. lensVL Wreq.responseBody))

-- | The selections on an issue that make up its 'Status'.
issueFields ∷ Text
issueFields = "title state stateReason assignees(first: 10) { nodes { login } } labels(first: 20) { nodes { name } }"

-- | The selections on a pull request that make up its 'Status'.
pullRequestFields ∷ Text
pullRequestFields =
  "title state isDraft reviewDecision assignees(first: 10) { nodes { login } } labels(first: 20) { nodes { name } } commits(last: 1) { nodes { commit { statusCheckRollup { state } } } }"

statusQuery ∷ Text
statusQuery =
  "query($owner: String!, $name: String!, $number: Int!) { repository(owner: $owner, name: $name) { issueOrPullRequest(number: $number) { ... on Issue { "
    <> issueFields
    <> " } ... on PullRequest { "
    <> pullRequestFields
    <> " } } } }"

-- | Unwrap @data.repository.<key>@ of an answer. Fails when GitHub returned nothing there.
answer ∷ Key → (Object → Parser a) → Value → Parser a
answer key parse = withObject "response" \response → do
  payload ← response .: "data"
  repository ← payload .: "repository"
  parse =<< repository .: key

-- | Read the 'Status' fields of an issue or pull request.
statusOf ∷ Object → Parser Status
statusOf item = do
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
          ( [stateName s.state <> foldMap (\r → " (" <> stateName r <> ")") (guard (s.state == "CLOSED") *> s.reason)]
              <> ["Entwurf" | s.draft]
          )
      )
    ]
      <> [("CI", stateName c) | Just c ← [s.checks]]
      <> [("Review", stateName r) | Just r ← [s.review]]
      <> [("Zugewiesen", Text.intercalate ", " s.assignees) | not (null s.assignees)]
      <> [("Labels", Text.intercalate ", " s.labels) | not (null s.labels)]

-- | The German name of a GitHub enum value, the value itself when there is none.
stateName ∷ Text → Text
stateName value = fromMaybe value (lookup value stateNames)

stateNames ∷ [(Text, Text)]
stateNames =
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
  , ("COMMENTED", "kommentiert")
  , ("DISMISSED", "verworfen")
  ]
