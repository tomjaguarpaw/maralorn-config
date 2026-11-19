module StatusScript.MailKind (MailKind (..), MailThread (..), classifyMail, mailFolders, showsFolder, shownIn) where

import Data.List qualified as List
import Data.Text qualified as Text
import Relude
import StatusScript.Mode (WorkMode (..))

data MailKind
  = HSPing
  | HSChat
  | HSGitHub
  | GitHub
  | EMail
  deriving stock (Eq, Show, Generic, Enum, Bounded)

-- | What a mail thread's 'MailKind' is judged by.
data MailThread = MkMailThread
  { subject ∷ Text
  -- ^ The subject of the thread's newest mail.
  , authors ∷ Text
  -- ^ The senders of the thread's mails, in one text.
  , messageIds ∷ Text
  -- ^ The Message-IDs of the thread's mails, in one text.
  }

classifyMail ∷ MailThread → MailKind
classifyMail thread
  | anyIn ["sent you a Ping", "@mentioned you in"] thread.subject = HSPing
  | anyIn ["Basecamp"] thread.authors || anyIn ["basecamp.com"] thread.messageIds = HSChat
  | anyIn ["heilmannsoftware"] thread.messageIds = HSGitHub
  | anyIn ["github.com"] thread.messageIds = GitHub
  | otherwise = EMail
 where
  anyIn = \needles haystack → any (`Text.isInfixOf` haystack) needles

-- | The mail folders whose unread threads the status overlay and the inbox offer, relative to the
--   Maildir base directory, each with the work mode from which all of them show.
mailFolders ∷ [(FilePath, WorkMode)]
mailFolders =
  [ ("hera/Inbox", Holiday)
  , ("hera/Code", Holiday)
  , ("heilmann/Inbox", Working)
  , ("hera/HS", Working)
  ]

-- | Whether the work mode shows every thread of the mail folder.
showsFolder ∷ WorkMode → FilePath → Bool
showsFolder mode folder = any (<= mode) (List.lookup folder mailFolders)

-- | Whether the work mode shows an unread mail thread of this kind in the mail folder: every
--   thread of a folder it shows in full, elsewhere the kinds it lets through.
shownIn ∷ WorkMode → FilePath → MailKind → Bool
shownIn mode folder kind = showsFolder mode folder || kind `elem` kinds
 where
  kinds = case mode of
    Holiday → [GitHub, EMail, HSPing]
    Available → [GitHub, EMail, HSPing, HSChat]
    Working → [minBound .. maxBound]
