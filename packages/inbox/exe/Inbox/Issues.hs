-- | Queues of open GitHub issues and pull requests, searched like status-script's warnings.
module Inbox.Issues (reviewQueue, discussQueue) where

import Data.Text qualified as Text
import Data.Time (ZonedTime, getZonedTime, utcToZonedTime, zonedTimeZone)
import GitHub (Issue (..), SimpleUser (..), getUrl, untagId, untagName)
import Inbox (Action (..), Item (..), Loaded, Queue (..), headerTypst, plainTypst, shortDate)
import Inbox.GitHub
  ( Ref
  , ReviewRequest (..)
  , authorRow
  , fetchReviewRequest
  , reviewRows
  , reviewTypst
  , statusRows
  , urlRef
  )
import Inbox.Mail (Links (..), openUrl)
import Relude

-- | The pull requests waiting for a review from me, oldest first, without those the given
--   pending mails are about: their mail screen shows the review request.
reviewQueue ∷ Links → [Ref] → Loaded [Issue] → Queue
reviewQueue linkMode = issueQueue "Reviews" (reviewItem linkMode)

-- | The queue of the given issues, oldest first, without those the given pending mails are
--   about: their mail screen shows the issue.
issueQueue ∷ Text → (Issue → Item) → [Ref] → Loaded [Issue] → Queue
issueQueue name item mailed issues =
  MkQueue
    { name
    , unread = False
    , items =
        issues <&> fmap \found →
          fromList . fmap item . sortOn (.issueCreatedAt) $
            filter (\issue → maybe True (`notElem` mailed) (urlRef . getUrl =<< issue.issueHtmlUrl)) found
    }

-- | The item header: the issue's title and creation date, then the given rows, then the given
--   'statusRows' with the issue's author after their link row.
issueHeader ∷ ZonedTime → Issue → [(Text, Text)] → [(Text, Text)] → Text
issueHeader now issue before status =
  headerTypst
    [ ("Subject", issue.issueTitle)
    , ("Date", shortDate now (utcToZonedTime (zonedTimeZone now) issue.issueCreatedAt))
    ]
    (before <> link <> [authorRow (untagName issue.issueUser.simpleUserLogin)] <> details)
 where
  (link, details) = splitAt 1 status

-- | „Auf GitHub öffnen“, unless the item is shown with clickable links.
openOnGitHub ∷ Links → Issue → Seq (Text, Action)
openOnGitHub linkMode issue =
  fromList [("Auf GitHub öffnen", Run (openUrl url)) | Just url ← [getUrl <$> issue.issueHtmlUrl], Listed ← [linkMode]]

-- | The open issues assigned to me for discussion, oldest first, without those the given
--   pending mails are about.
discussQueue ∷ Links → [Ref] → Loaded [Issue] → Queue
discussQueue linkMode = issueQueue "Discuss" (discussItem linkMode)

discussItem ∷ Links → Issue → Item
discussItem linkMode issue =
  MkItem
    { key = "discuss:" <> show (untagId issue.issueId)
    , version = show issue.issueUpdatedAt
    , open = do
        now ← getZonedTime
        pure
          ( Text.intercalate "\n\n" $
              issueHeader now issue [] (foldMap (`statusRows` Nothing) (urlRef . getUrl =<< issue.issueHtmlUrl))
                : [plainTypst body | Just body ← [issue.issueBody], not (Text.null (Text.strip body))]
          , openOnGitHub linkMode issue
          )
    }

reviewItem ∷ Links → Issue → Item
reviewItem linkMode issue =
  MkItem
    { key = "review:" <> show (untagId issue.issueId)
    , version = show issue.issueUpdatedAt
    , open = do
        now ← getZonedTime
        request ← join <$> traverse fetchReviewRequest ref
        let header = issueHeader now issue (foldMap (reviewRows now) request) (foldMap (\r → statusRows r ((.status) <$> request)) ref)
        pure
          ( Text.intercalate "\n\n" (header : foldMap (fmap snd . reviewTypst now mempty) request)
          , openOnGitHub linkMode issue
          )
    }
 where
  ref = urlRef . getUrl =<< issue.issueHtmlUrl
