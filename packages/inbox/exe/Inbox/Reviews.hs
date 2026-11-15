-- | Open GitHub review requests, searched like status-script's “HS Review” warning.
module Inbox.Reviews (reviewQueue) where

import Data.Text qualified as Text
import Data.Time (getZonedTime, utcToZonedTime, zonedTimeZone)
import GitHub (Issue (..), SimpleUser (..), getUrl, untagId, untagName)
import Inbox (Action (..), Item (..), Queue (..), headerTypst, shortDate)
import Inbox.GitHub (Ref, ReviewRequest (..), fetchReviewRequest, reviewRows, reviewTypst, statusRows, urlRef)
import Inbox.Mail (Links (..), openUrl)
import Relude
import StatusScript.Modules.GitHub (getToken, reviewRequests)

-- | The pull requests waiting for a review from me, oldest first, without those the given
--   pending mails are about: their mail screen shows the review request.
reviewQueue ∷ Links → IO [Ref] → Queue
reviewQueue linkMode mailed =
  MkQueue
    { name = "Reviews"
    , unread = False
    , fetch = do
        refs ← mailed
        requests ← reviewRequests =<< getToken
        pure . fromList . fmap (reviewItem linkMode) . sortOn (.issueCreatedAt) $
          filter (\issue → maybe True (`notElem` refs) (urlRef . getUrl =<< issue.issueHtmlUrl)) requests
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
          ( Text.intercalate "\n\n" (header : foldMap (reviewTypst now) request)
          , fromList [("Auf GitHub öffnen", Update (openUrl url)) | Just url ← [htmlUrl], Listed ← [linkMode]]
          )
    }
 where
  htmlUrl = getUrl <$> issue.issueHtmlUrl
  ref = urlRef =<< htmlUrl
