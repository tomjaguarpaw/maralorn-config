-- | Folders of the local Maildir as queues. Actions only change the Maildir; mbsync carries the changes to the server.
module Inbox.Mail (Folder (..), Pass (..), mailQueue) where

import Data.Char (isSpace)
import Data.Text qualified as Text
import Inbox (Action (..), Item (..), Queue (..), typstText)
import Inbox.WorkMode (WorkMode)
import Network.Wreq (FormParam ((:=)), post)
import Relude
import System.Directory (removeFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.Process.Typed (byteStringInput, readProcess, readProcessStdout_, runProcess_, setStdin)
import System.Process.Typed qualified as Process

-- | A local maildir folder to work through and where its mails are filed. Paths are
--   relative to the Maildir base directory.
data Folder = MkFolder
  { name ∷ Text
  -- ^ Queue name shown above every mail.
  , path ∷ FilePath
  -- ^ The folder to work through, e.g. @hera/Inbox@.
  , archive ∷ FilePath
  -- ^ Where “Archivieren” and “Abbestellen” file a mail.
  , spam ∷ FilePath
  -- ^ Where “Spam” files a mail.
  , shownFrom ∷ WorkMode
  -- ^ The folder is only offered while the work mode is at least this.
  }

-- | Which mails of a folder a queue offers.
data Pass
  = -- | Mails without the seen flag.
    Unread
  | -- | Mails with the seen flag.
    Read
  deriving stock (Eq, Show)

-- | The mails of a folder in one pass, oldest first.
mailQueue ∷ Pass → Folder → Queue
mailQueue selection folder =
  MkQueue
    { name =
        folder.name <> case selection of
          Unread → " (ungelesen)"
          Read → " (gelesen)"
    , fetch = do
        let seen = case selection of
              Unread → "-s"
              Read → "-S"
        listed ← readProcessStdout_ (Process.proc "mlist" [seen, maildir </> folder.path])
        sorted ← readProcessStdout_ (setStdin (byteStringInput listed) (Process.proc "msort" ["-d"]))
        pure $ fromList (mailItem folder . toString <$> lines (decodeUtf8 sorted))
    }

mailItem ∷ Folder → FilePath → Item
mailItem folder file =
  MkItem
    { key = "mail:" <> toText (takeWhile (/= ':') (takeFileName file))
    , open = do
        shown ← readProcessStdout_ (Process.proc "mshow" ["-n", "-N", "-h", "from:to:cc:date:subject", file])
        (code, header, _) ← readProcess (Process.proc "mhdr" ["-h", "list-unsubscribe", file])
        let unsubscribeUrl = case code of
              ExitSuccess → githubUnsubscribe (decodeUtf8 header)
              _ → Nothing
        let full = Text.strip (decodeUtf8 shown)
            short = shorten full
        pure
          ( typstText (fromMaybe full short)
          , mailActions folder [file] unsubscribeUrl <> fromList [("Ganz lesen", Display full) | isJust short]
          )
    }

-- | The mail without quoted history and capped at 'shownLines' body lines, with a marker
--   for what was cut; 'Nothing' when nothing would be cut. The header block up to the first
--   empty line is kept as is.
shorten ∷ Text → Maybe Text
shorten mail
  | removed == 0 = Nothing
  | otherwise = Just (Text.intercalate "\n" (header <> kept <> ["", "[… " <> show removed <> " Zeilen gekürzt]"]))
 where
  (header, body) = break Text.null (Text.lines mail)
  kept = take shownLines (filter (not . (">" `Text.isPrefixOf`)) (takeWhile (not . attribution) body))
  removed = length body - length kept
  attribution line = any (`Text.isSuffixOf` Text.stripEnd line) ["wrote:", "schrieb:"]

-- | How many body lines a shortened mail shows.
shownLines ∷ Int
shownLines = 30

-- | What can be done with mails of one folder, handled together.
mailActions ∷ Folder → [FilePath] → Maybe Text → Seq (Text, Action)
mailActions folder files unsubscribeUrl =
  fromList $
    [ ("Archivieren", Act archive)
    , ("Später lesen", Act (move readLater))
    , ("Aufgabe", Act (move todo))
    ]
      <> [("Abbestellen", Act (unsubscribe url >> archive)) | url ← toList unsubscribeUrl]
      <> [ ("Spam", Act (move folder.spam))
         , ("Löschen", Choose "Wirklich löschen?" (one ("Löschen", Act (traverse_ removeFile files))))
         ]
 where
  move target = refile target files
  archive = move folder.archive

-- | Mark mails seen and move them into another folder.
refile ∷ FilePath → [FilePath] → IO ()
refile target files = do
  seen ←
    readProcessStdout_
      (setStdin (byteStringInput (encodeUtf8 (unlines (toText <$> files)))) (Process.proc "mflag" ["-S", "-v"]))
  runProcess_ (setStdin (byteStringInput seen) (Process.proc "mrefile" [maildir </> target]))

-- | The one-click unsubscribe URL of a GitHub notification, from its List-Unsubscribe header.
githubUnsubscribe ∷ Text → Maybe Text
githubUnsubscribe =
  find ("https://github.com/notifications/unsubscribe/one-click/" `Text.isPrefixOf`)
    . fmap (Text.dropAround (\c → c == '<' || c == '>' || isSpace c))
    . Text.splitOn ","

-- | Unsubscribe with an RFC 8058 one-click POST.
unsubscribe ∷ Text → IO ()
unsubscribe url = void $ post (toString url) ["List-Unsubscribe" := ("One-Click" ∷ Text)]

maildir, readLater, todo ∷ FilePath
maildir = "/home/maralorn/Maildir"
readLater = "hera/Move/readlater"
todo = "hera/Move/todo"
