module StatusScript.MailKind (MailKind (..), MailThread (..), classifyMail, shownIn) where

import Data.Text qualified as Text
import Relude
import StatusScript.Mode (Mode (..), Modes, WorkMode (..))

data MailKind
  = HSPing
  | HSChat
  | HSGitHub
  | GitHub
  | FlatAlert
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
  | anyIn ["ImmoScout24"] thread.authors
      || anyIn ["Ein neues Immobilien-Angebot", "Neue Immobilien in", "Treffer zu deiner Suche"] thread.subject =
      FlatAlert
  | otherwise = EMail
 where
  anyIn = \needles haystack → any (`Text.isInfixOf` haystack) needles

-- | Whether the status overlay shows a mail thread of this kind in these modes, given whether
--   the thread is unread.
shownIn ∷ Modes → Bool → MailKind → Bool
shownIn modes isUnread kind = kind `elem` kinds && (isUnread || not onlyUnread)
 where
  (kinds, onlyUnread) = case modes of
    (DND, _) → ([], True)
    (Sort, Working) → ([minBound .. maxBound], False)
    (Sort, _) → ([GitHub, EMail, FlatAlert], False)
    (Normal, Holiday) → ([GitHub, EMail, HSPing, FlatAlert], True)
    (Normal, Available) → ([GitHub, EMail, HSPing, HSChat, FlatAlert], True)
    (Normal, Working) → ([minBound .. maxBound], True)
