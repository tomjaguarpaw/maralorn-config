-- | Folders of the local Maildir as queues. Actions only change the Maildir; mbsync carries the changes to the server.
module Inbox.Mail (Folder (..), Pass (..), mailQueue, startSync) where

import Control.Concurrent (forkIO)
import Data.Char (isSpace)
import Data.Text qualified as Text
import Inbox (Action (..), Item (..), Queue (..), typstText)
import Inbox.WorkMode (WorkMode)
import Network.Wreq (FormParam ((:=)), post)
import Relude
import System.Directory (removeFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
import System.Process.Typed (byteStringInput, readProcess, readProcessStdout_, runProcess, runProcess_, setStdin)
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

-- | The mails of a folder in one pass, oldest first. The action passed in asks for the
--   Maildir to be synced and runs after every change.
mailQueue ∷ IO () → Pass → Folder → Queue
mailQueue requestSync selection folder =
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
        pure $ fromList (mailItem requestSync folder . toString <$> lines (decodeUtf8 sorted))
    }

mailItem ∷ IO () → Folder → FilePath → Item
mailItem requestSync folder file =
  MkItem
    { key = "mail:" <> toText (takeWhile (/= ':') (takeFileName file))
    , open = do
        shown ← readProcessStdout_ (Process.proc "mshow" ["-n", "-N", "-h", "from:to:cc:date:subject", file])
        (code, header, _) ← readProcess (Process.proc "mhdr" ["-h", "list-unsubscribe", file])
        let unsubscribeUrl = case code of
              ExitSuccess → githubUnsubscribe (decodeUtf8 header)
              _ → Nothing
        pure (typstText (Text.strip (decodeUtf8 shown)), mailActions requestSync folder [file] unsubscribeUrl)
    }

-- | What can be done with mails of one folder, handled together.
mailActions ∷ IO () → Folder → [FilePath] → Maybe Text → Seq (Text, Action)
mailActions requestSync folder files unsubscribeUrl =
  fromList $
    [ ("Archivieren", Act archive)
    , ("Später lesen", Act (move readLater))
    , ("Aufgabe", Act (move todo))
    ]
      <> [("Abbestellen", Act (unsubscribe url >> archive)) | url ← toList unsubscribeUrl]
      <> [ ("Spam", Act (move folder.spam))
         , ("Löschen", Choose "Wirklich löschen?" (one ("Löschen", Act (traverse_ removeFile files >> requestSync))))
         ]
 where
  move target = refile target files >> requestSync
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

-- | Start a thread that runs @quick-mail-sync@ on request; requests made while it runs
--   are folded into one further run. Returns the request action.
startSync ∷ IO (IO ())
startSync = do
  pending ← newEmptyMVar
  _ ← forkIO $ forever do
    takeMVar pending
    void $ runProcess (Process.proc "quick-mail-sync" [])
  pure $ void (tryPutMVar pending ())
