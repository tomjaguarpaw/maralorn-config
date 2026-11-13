-- | Open GitHub review requests, searched like status-script's “HS Review” warning.
module Inbox.Reviews (reviewQueue) where

import GitHub (Issue (..), SimpleUser (..), getUrl, untagId, untagName)
import Inbox (Action (..), Item (..), Queue (..), typstLiteral, typstText)
import Inbox.Mail (Links (..), openUrl)
import Relude
import StatusScript.Modules.GitHub (getToken, reviewRequests)

-- | The pull requests waiting for a review from me, oldest first.
reviewQueue ∷ Links → Queue
reviewQueue linkMode =
  MkQueue
    { name = "Reviews"
    , unread = False
    , fetch = fromList . fmap (reviewItem linkMode) . sortOn (.issueCreatedAt) <$> (reviewRequests =<< getToken)
    }

reviewItem ∷ Links → Issue → Item
reviewItem linkMode issue =
  MkItem
    { key = "review:" <> show (untagId issue.issueId)
    , version = show issue.issueUpdatedAt
    , context = Nothing
    , open =
        pure
          ( typstText (untagName issue.issueUser.simpleUserLogin <> ": " <> issue.issueTitle)
              <> foldMap (\url → "\n\n#link(" <> typstLiteral url <> ")") htmlUrl
          , fromList [("Auf GitHub öffnen", Update (openUrl url)) | Just url ← [htmlUrl], Listed ← [linkMode]]
          )
    }
 where
  htmlUrl = getUrl <$> issue.issueHtmlUrl
