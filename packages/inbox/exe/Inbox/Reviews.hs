-- | Open GitHub review requests, searched like status-script's “HS Review” warning.
module Inbox.Reviews (reviewQueue) where

import Data.Text qualified as Text
import Data.Time (getZonedTime, utcToZonedTime, zonedTimeZone)
import GitHub (Issue (..), SimpleUser (..), getUrl, untagId, untagName)
import Inbox (Action (..), Item (..), Loaded, Queue (..), headerTypst, shortDate)
import Inbox.GitHub (Ref, ReviewRequest (..), fetchReviewRequest, reviewRows, reviewTypst, statusRows, urlRef)
import Inbox.Mail (Links (..), openUrl)
import Relude

-- | The pull requests waiting for a review from me, oldest first, without those the given
--   pending mails are about: their mail screen shows the review request.
reviewQueue ∷ Links → [Ref] → Loaded [Issue] → Queue
reviewQueue linkMode mailed requests =
  MkQueue
    { name = "Reviews"
    , unread = False
    , items =
        requests <&> fmap \issues →
          fromList . fmap (reviewItem linkMode) . sortOn (.issueCreatedAt) $
            filter (\issue → maybe True (`notElem` mailed) (urlRef . getUrl =<< issue.issueHtmlUrl)) issues
    }

reviewItem ∷ Links → Issue → Item
reviewItem linkMode issue =
  MkItem
    { key = "review:" <> show (untagId issue.issueId)
    , version = show issue.issueUpdatedAt
    , open = do
        now ← getZonedTime
        request ← join <$> traverse fetchReviewRequest ref
        let header =
              headerTypst
                [ ("Subject", issue.issueTitle)
                , ("From", untagName issue.issueUser.simpleUserLogin)
                , ("Date", shortDate now (utcToZonedTime (zonedTimeZone now) issue.issueCreatedAt))
                ]
                (foldMap (reviewRows now) request <> foldMap (\r → statusRows r ((.status) <$> request)) ref)
        pure
          ( Text.intercalate "\n\n" (header : foldMap (fmap snd . reviewTypst now mempty) request)
          , fromList [("Auf GitHub öffnen", Run (openUrl url)) | Just url ← [htmlUrl], Listed ← [linkMode]]
          )
    }
 where
  htmlUrl = getUrl <$> issue.issueHtmlUrl
  ref = urlRef =<< htmlUrl
