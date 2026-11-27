-- | The state of GitHub issues and pull requests that notification mails are about, read with
--   the read-only token.
module Inbox.GitHub
  ( Ref
  , Status (..)
  , ReviewRequest (..)
  , Comment (..)
  , githubRef
  , urlRef
  , refUrl
  , fetchState
  , fetchReviewRequest
  , authorRow
  , statusRows
  , reviewRows
  , reviewTypst
  )
where

import Control.Exception (try)
import Data.Aeson (Key, Object, Value, eitherDecode', object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.List (lookup)
import Data.Set qualified as Set
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Data.Time (UTCTime, ZonedTime, utcToZonedTime, zonedTimeZone)
import Inbox (plainTypst, shortDate, typstLiteral, typstText)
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
  , author ∷ Text
  -- ^ The GitHub login of whoever opened it; @ghost@ for a deleted account.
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

-- | A pull request that asks me for a review, with what decides how to review it.
data ReviewRequest = MkReviewRequest
  { status ∷ Status
  -- ^ The state every pull request in the inbox shows.
  , requested ∷ Bool
  -- ^ GitHub currently lists me among the pull request's requested reviewers; a request to a
  --   team I am in does not count.
  , description ∷ Text
  -- ^ The pull request's description as plain text; empty when it has none.
  , requestedAt ∷ Maybe UTCTime
  -- ^ When I was last asked directly for a review; 'Nothing' when none of the last 20 review
  --   requests named me, e.g. when a team was asked.
  , myReview ∷ Maybe Comment
  -- ^ My latest submitted review; 'Nothing' when I have not reviewed the pull request.
  , outdated ∷ Bool
  -- ^ The pull request's head is no longer the commit of 'myReview'; 'False' without one.
  , discussion ∷ [Comment]
  -- ^ The comments and reviews among the latest 20, oldest first by when they were written or
  --   submitted, without reviews that have no verdict, text or open comment on the code.
  , messageId ∷ Text
  -- ^ The Message-ID of GitHub's notification mail announcing the pull request, angle brackets included.
  }
  deriving stock (Eq, Show)

-- | A comment on a pull request, or a submitted review of it.
data Comment = MkComment
  { author ∷ Text
  -- ^ The GitHub login; @ghost@ for a deleted account.
  , at ∷ UTCTime
  -- ^ When it was written or submitted.
  , verdict ∷ Maybe Text
  -- ^ A review's state, e.g. @APPROVED@; 'Nothing' for a comment.
  , text ∷ Text
  -- ^ The body as plain text; may be empty for a review.
  , inline ∷ [(Text, Text)]
  -- ^ A review's comments on the code that are not in a resolved thread, as (file path, text);
  --   empty for a comment.
  , messageId ∷ Maybe Text
  -- ^ The Message-ID of GitHub's notification mail about it, angle brackets included, e.g.
  --   @<o/r/pull/7/c123@github.com>@ for a comment or @<o/r/pull/7/review/456@github.com>@ for a review; 'Nothing'
  --   when GitHub gives no id, so no mail matches it.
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
refUrl ref = "https://github.com/" <> refPath ref

-- | The path naming the issue or pull request on github.com and in its notifications' Message-IDs,
--   e.g. @owner/repo/pull/7@.
refPath ∷ Ref → Text
refPath ref = ref.owner <> "/" <> ref.repo <> "/" <> segment <> "/" <> show ref.number
 where
  segment = case ref.kind of
    Issue → "issues"
    PullRequest → "pull"

-- | The Message-ID of a GitHub notification about the issue or pull request, given what follows
--   its path, e.g. @/c123@; the empty text gives the mail announcing it.
mailId ∷ Ref → Text → Text
mailId ref suffix = "<" <> refPath ref <> suffix <> "@github.com>"

-- | The current state from the GitHub API; 'Nothing' when GitHub cannot be asked or does not know it.
fetchStatus ∷ Ref → IO (Maybe Status)
fetchStatus ref = askGitHub statusQuery ref (answer "issueOrPullRequest" statusOf)

-- | The review request details from the GitHub API; 'Nothing' when GitHub cannot be asked or does not know it.
fetchReviewRequest ∷ Ref → IO (Maybe ReviewRequest)
fetchReviewRequest ref = askGitHub reviewQuery ref (answer "pullRequest" (reviewRequestOf ref))

-- | The state of an issue or pull request, and the review request when it is a pull request
--   that asks me for a review; one query either way.
fetchState ∷ Ref → IO (Maybe Status, Maybe ReviewRequest)
fetchState ref = case ref.kind of
  Issue → (,) <$> fetchStatus ref <*> pure Nothing
  PullRequest → fetchReviewRequest ref <&> \request → ((.status) <$> request, find (.requested) request)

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
issueFields =
  "title author { login } state stateReason assignees(first: 10) { nodes { login } } labels(first: 20) { nodes { name } }"

-- | The selections on a pull request that make up its 'Status'.
pullRequestFields ∷ Text
pullRequestFields =
  "title author { login } state isDraft reviewDecision assignees(first: 10) { nodes { login } } labels(first: 20) { nodes { name } } commits(last: 1) { nodes { commit { statusCheckRollup { state } } } }"

statusQuery ∷ Text
statusQuery =
  "query($owner: String!, $name: String!, $number: Int!) { repository(owner: $owner, name: $name) { issueOrPullRequest(number: $number) { ... on Issue { "
    <> issueFields
    <> " } ... on PullRequest { "
    <> pullRequestFields
    <> " } } } }"

-- | The selections on a review that make up a 'Comment'.
reviewFields ∷ Text
reviewFields =
  "fullDatabaseId author { login } state submittedAt bodyText comments(first: 10) { nodes { id path bodyText replyTo { id } } }"

-- | The query for everything a 'ReviewRequest' holds.
reviewQuery ∷ Text
reviewQuery =
  "query($owner: String!, $name: String!, $number: Int!) { repository(owner: $owner, name: $name) { pullRequest(number: $number) { "
    <> pullRequestFields
    <> " bodyText headRefOid reviewRequests(first: 20) { nodes { requestedReviewer { ... on User { isViewer } } } } viewerLatestReview { "
    <> reviewFields
    <> " commit { oid } } reviewThreads(last: 100) { nodes { isResolved comments(first: 1) { nodes { id } } } } requests: timelineItems(itemTypes: [REVIEW_REQUESTED_EVENT], last: 20) { nodes { ... on ReviewRequestedEvent { createdAt requestedReviewer { ... on User { isViewer } } } } } discussion: timelineItems(itemTypes: [ISSUE_COMMENT, PULL_REQUEST_REVIEW], last: 20) { nodes { ... on IssueComment { fullDatabaseId author { login } createdAt bodyText } ... on PullRequestReview { "
    <> reviewFields
    <> " } } } } } }"

-- | How many of the latest comments and reviews no mail shows 'reviewTypst' keeps.
shownComments ∷ Int
shownComments = 3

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
  author ← maybe (pure "ghost") (.: "login") =<< item .:? "author"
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
  pure MkStatus{title, author, state = itemState, reason, draft, review, checks, assignees, labels}

-- | Read a comment or review; 'Nothing' for a pending review. Inline comments in the threads
--   whose first comment is in the set are dropped.
commentOf ∷ Ref → Set Text → Object → Parser (Maybe Comment)
commentOf ref resolved node = do
  author ← maybe (pure "ghost") (.: "login") =<< node .:? "author"
  verdict ← node .:? "state"
  databaseId ∷ Maybe Text ← node .:? "fullDatabaseId"
  let messageId = mailId ref . ((if isJust verdict then "/review/" else "/c") <>) <$> databaseId
  at ← node .:? (if isJust verdict then "submittedAt" else "createdAt")
  text ← node .: "bodyText"
  comments ← node .:? "comments"
  inline ← case comments of
    Nothing → pure []
    Just connection → do
      nodes ← connection .: "nodes"
      fmap catMaybes . forM nodes $ \comment → do
        commentId ← comment .: "id"
        parent ← traverse (.: "id") =<< comment .:? "replyTo"
        path ← comment .: "path"
        body ← comment .: "bodyText"
        pure ((path, body) <$ guard (Set.notMember (fromMaybe commentId parent) resolved))
  pure (at <&> \written → MkComment{author, at = written, verdict, text, inline, messageId})

-- | Whether a review request names me as the reviewer.
viewerAsked ∷ Object → Parser Bool
viewerAsked node = do
  reviewer ← node .:? "requestedReviewer"
  maybe (pure False) (fmap (fromMaybe False) . (.:? "isViewer")) reviewer

-- | Read the 'ReviewRequest' fields of a pull request.
reviewRequestOf ∷ Ref → Object → Parser ReviewRequest
reviewRequestOf ref item = do
  status ← statusOf item
  description ← item .: "bodyText"
  headRefOid ∷ Text ← item .: "headRefOid"
  threads ← (.: "nodes") =<< item .: "reviewThreads"
  resolved ←
    Set.fromList . catMaybes <$> forM threads \thread → do
      isResolved ← thread .: "isResolved"
      firsts ← (.: "nodes") =<< thread .: "comments"
      case firsts of
        threadStart : _ | isResolved → Just <$> threadStart .: "id"
        _ → pure Nothing
  events ← (.: "nodes") =<< item .: "requests"
  asked ← forM events \event → do
    isViewer ← viewerAsked event
    createdAt ← event .: "createdAt"
    pure (createdAt <$ guard isViewer)
  let requestedAt = viaNonEmpty last (catMaybes asked)
  latest ← item .:? "viewerLatestReview"
  myReview ← join <$> traverse (commentOf ref resolved) latest
  open ∷ [Object] ← (.: "nodes") =<< item .: "reviewRequests"
  requested ← or <$> traverse viewerAsked open
  reviewedOid ← maybe (pure Nothing) (\review → traverse (.: "oid") =<< review .:? "commit") latest
  let outdated = isJust myReview && reviewedOid /= Just headRefOid
  nodes ← (.: "nodes") =<< item .: "discussion"
  comments ← catMaybes <$> traverse (commentOf ref resolved) nodes
  let substantial c = c.verdict /= Just "COMMENTED" || not (Text.null (Text.strip c.text)) || not (null c.inline)
      discussion = sortOn (.at) (filter substantial comments)
  pure
    MkReviewRequest{status, requested, description, requestedAt, myReview, outdated, discussion, messageId = mailId ref ""}

-- | The header-table row (label, typst code) naming the given GitHub login as the author.
authorRow ∷ Text → (Text, Text)
authorRow login = ("Autor", typstLiteral login)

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

-- | Header-table rows (label, typst code) for a review request: when I was asked and my latest review.
reviewRows ∷ ZonedTime → ReviewRequest → [(Text, Text)]
reviewRows now r =
  [("Angefragt", typstLiteral (localTime now t)) | Just t ← [r.requestedAt]]
    <> [("Mein Review", typstLiteral (maybe "noch keins" mine r.myReview))]
 where
  mine c =
    Text.intercalate
      ", "
      (foldMap (one . stateName) c.verdict <> [localTime now c.at] <> ["seitdem neue Commits" | r.outdated])

-- | Typst blocks below the header for a review request, each with when it was written, leaving out
--   what the notification mails with the given Message-IDs show: the description, without a time as
--   it comes first, then the latest comments and reviews, each review with its comments on the code.
reviewTypst ∷ ZonedTime → Set Text → ReviewRequest → [(Maybe UTCTime, Text)]
reviewTypst now mailed r =
  [(Nothing, plainTypst r.description) | not (isBlank r.description), Set.notMember r.messageId mailed]
    <> [(Just c.at, block c) | c ← latest]
 where
  latest = reverse (take shownComments (reverse (filter (\c → maybe True (`Set.notMember` mailed) c.messageId) r.discussion)))
  block c =
    "#strong("
      <> typstLiteral c.author
      <> ") "
      <> typstText (localTime now c.at <> foldMap (\v → " — " <> stateName v) c.verdict)
      <> (if isBlank c.text then "" else "\n\n" <> plainTypst c.text)
      <> foldMap (\(path, body) → "\n\n#emph(" <> typstLiteral path <> ")\n\n" <> plainTypst body) c.inline

-- | A time in the zone of @now@, in the short form shown in the inbox.
localTime ∷ ZonedTime → UTCTime → Text
localTime now t = shortDate now (utcToZonedTime (zonedTimeZone now) t)

-- | Whether a text has nothing but whitespace.
isBlank ∷ Text → Bool
isBlank = Text.null . Text.strip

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
