-- | Folders of the local Maildir as queues. Most actions only change the Maildir, and mbsync carries
--   those changes to the server; “Aufgabe” creates a task in Vikunja and “Abbestellen” sends an
--   unsubscribe request, both over HTTP.
module Inbox.Mail
  ( Folder (..)
  , MailQueue (..)
  , Links (..)
  , Pass (..)
  , Thread
  , keepListed
  , listMail
  , mailQueue
  , mailChanges
  , mailRefs
  , maildir
  , openUrl
  )
where

import Bluefin.Dialog (Dialog, effectIO)
import Bluefin.IO (IOE)
import Control.Concurrent.Async (mapConcurrently)
import Data.Char (isDigit, isSpace)
import Data.List (lookup)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (UTCTime, ZonedTime, getZonedTime, utcToLocalZonedTime, zonedTimeToUTC)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Inbox
  ( Action (..)
  , Item (..)
  , Loaded
  , Queue (..)
  , attempt
  , headerTypst
  , plainTypst
  , shortDate
  , signal
  , typstLiteral
  , typstText
  , urlAt
  , withNote
  )
import Inbox.GitHub
  ( Ref
  , Status (author)
  , authorRow
  , fetchState
  , githubRef
  , refUrl
  , reviewRows
  , reviewTypst
  , statusRows
  )
import Network.Wreq (FormParam ((:=)), Options, post)
import Reflex (Event)
import Relude
import StatusScript.MailKind (MailKind, MailThread (..), classifyMail, shownIn, showsFolder)
import StatusScript.Mode (WorkMode)
import System.Directory (listDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FSNotify qualified as Notify
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.Process.Typed
  ( byteStringInput
  , nullStream
  , readProcess
  , readProcessStdout_
  , runProcess_
  , setNewSession
  , setStderr
  , setStdin
  , setStdout
  , startProcess
  )
import System.Process.Typed qualified as Process
import Vikunja (createTask, mailTask)

-- | A local maildir folder and where its mails are filed. Paths are relative to the Maildir
--   base directory.
data Folder = MkFolder
  { path ∷ FilePath
  -- ^ The folder to work through, e.g. @hera/Inbox@.
  , archive ∷ FilePath
  -- ^ Where “Archivieren” and “Abbestellen” file a mail.
  , spam ∷ FilePath
  -- ^ Where “Spam” files a mail.
  }

-- | Mail folders worked through as one queue.
data MailQueue = MkMailQueue
  { name ∷ Text
  -- ^ The queue's name in both passes, shown above every item.
  , folders ∷ [Folder]
  -- ^ Worked through in this order, each folder's threads oldest first.
  }

-- | Which threads of a folder a queue offers.
data Pass
  = -- | Threads with at least one mail without the seen flag.
    Unread
  | -- | Threads whose mails all have the seen flag.
    Read
  deriving stock (Eq, Show)

-- | A thread of a folder as listed, before a pass picks its threads.
data Thread = MkThread
  { files ∷ NonEmpty FilePath
  -- ^ The thread's mails, oldest first.
  , ref ∷ Maybe Ref
  -- ^ The GitHub issue or pull request it is about, if any.
  , kind ∷ MailKind
  -- ^ How the status overlay classifies it.
  , messageIds ∷ Set Text
  -- ^ The Message-IDs of its mails, angle brackets included.
  }

-- | A mail as mshow shows it.
data Mail = MkMail
  { headers ∷ [(Text, Text)]
  -- ^ The shown header fields in mshow's order, e.g. @("From", "Alice <alice@example.org>")@.
  , parts ∷ [Part]
  -- ^ The shown body parts in order.
  , sent ∷ Maybe UTCTime
  -- ^ When it was sent; 'Nothing' when its Date header is missing or unreadable.
  }

-- | One shown body part.
data Part = MkPart
  { format ∷ Format
  , text ∷ Text
  }

-- | How a body part is written.
data Format
  = -- | Plain text, shown literally.
    Plain
  | -- | Markdown converted from an HTML part, shown with its structure.
    Markdown
  deriving stock Eq

-- | How the user follows links in a mail.
data Links
  = -- | A frontend away from the user's desktop, the web service: links in the mail can only be
    --   clicked.
    Clickable
  | -- | A frontend on the user's desktop, the terminal or the window: links are numbered, a “Links”
    --   action lists them and opens the chosen one, and links in the window can still be clicked.
    Listed

-- | The threads of a queue's folders in one pass that are offered in the given work mode: each
--   folder's threads ordered by their oldest mail, the folders in order. No items while the work
--   mode or the listing is still loading.
mailQueue ∷ Options → Links → Loaded WorkMode → Pass → Loaded (Map FilePath (Either Text [Thread])) → MailQueue → Queue
mailQueue opts linkMode loadedMode selection loadedListing queue =
  MkQueue
    { name = queue.name
    , unread = selection == Unread
    , items = do
        modeResult ← loadedMode
        listingResult ← loadedListing
        pure do
          mode ← modeResult
          listing ← listingResult
          fromList . concat <$> forM queue.folders \folder → do
            listed ← fromMaybe (Left (toText folder.path <> ": nicht gelistet")) (Map.lookup folder.path listing)
            pure
              ( fmap
                  (mailItem opts linkMode folder)
                  (filter (offers mode selection folder) listed)
              )
    }

-- | The GitHub issues and pull requests the threads offered in the given work mode are about,
--   in either pass.
mailRefs ∷ WorkMode → [MailQueue] → Map FilePath (Either Text [Thread]) → [Ref]
mailRefs mode queues listing =
  [ ref
  | queue ← queues
  , folder ← queue.folders
  , Just (Right found) ← [Map.lookup folder.path listing]
  , thread ← found
  , any (\selection → offers mode selection folder thread) [Unread, Read]
  , Just ref ← [thread.ref]
  ]

-- | A new listing of the folders, keeping a folder's last listing while listing it again fails.
keepListed
  ∷ Map FilePath (Either Text [Thread]) → Map FilePath (Either Text [Thread]) → Map FilePath (Either Text [Thread])
keepListed = Map.unionWith \new old → case (new, old) of
  (Left _, Right _) → old
  _ → new

-- | Every folder of the queues listed concurrently, by its path; 'Left' for a folder that could
--   not be listed.
listMail ∷ [MailQueue] → IO (Map FilePath (Either Text [Thread]))
listMail queues =
  Map.fromList
    <$> mapConcurrently (\folder → (folder.path,) <$> attempt (listFolder folder)) (concatMap (.folders) queues)

-- | An event at every change in the queues' folders, until the program ends. A folder that cannot be
--   watched is logged and left unwatched; its listing shows why it cannot be read.
mailChanges ∷ IOE e → [MailQueue] → Dialog e t () (Event t ())
mailChanges io queues = signal >>> effectIO io (\(changes, changed) → changes <$ watch changed)
 where
  watch changed = do
    manager ← Notify.startManager
    for_ (concatMap (.folders) queues) \folder →
      for_ ["new", "cur"] \sub →
        void (attempt (Notify.watchDir manager (maildir </> folder.path </> sub) (const True) (const changed)))

-- | A folder's threads, ordered by their oldest mail.
listFolder ∷ Folder → IO [Thread]
listFolder folder = do
  listed ← readProcessStdout_ (Process.proc "mlist" [maildir </> folder.path])
  sorted ← readProcessStdout_ (setStdin (byteStringInput listed) (Process.proc "msort" ["-d"]))
  threaded ← readProcessStdout_ (setStdin (byteStringInput sorted) (Process.proc "mthread" []))
  (_, ids, _) ← readProcess (setStdin (byteStringInput sorted) (Process.proc "mhdr" ["-H", "-M", "-h", "message-id"]))
  (_, froms, _) ← readProcess (setStdin (byteStringInput sorted) (Process.proc "mhdr" ["-H", "-d", "-h", "from"]))
  (_, subjects, _) ← readProcess (setStdin (byteStringInput sorted) (Process.proc "mhdr" ["-H", "-d", "-h", "subject"]))
  let messageIdOf = headerValues (decodeUtf8 ids)
      fromOf = headerValues (decodeUtf8 froms)
      subjectOf = headerValues (decodeUtf8 subjects)
      refOf files = asum (githubRef <$> reverse (mapMaybe (`Map.lookup` messageIdOf) (toList files)))
      kindOf files =
        classifyMail
          MkMailThread
            { subject = fromMaybe "" (Map.lookup (last files) subjectOf)
            , authors = Text.intercalate ", " (mapMaybe (`Map.lookup` fromOf) (toList files))
            , messageIds = Text.unwords (mapMaybe (`Map.lookup` messageIdOf) (toList files))
            }
  pure
    [ MkThread
        { files
        , ref = refOf files
        , kind = kindOf files
        , messageIds = Set.fromList (Text.strip <$> mapMaybe (`Map.lookup` messageIdOf) (toList files))
        }
    | files ← threads messageIdOf (toString <$> lines (decodeUtf8 sorted)) (decodeUtf8 threaded)
    ]

-- | Whether a pass offers a listed thread of the folder in the given work mode: an unread one
--   when the status overlay shows it, a read one when the work mode shows the whole folder.
offers ∷ WorkMode → Pass → Folder → Thread → Bool
offers mode selection folder thread = case selection of
  Unread → not (all seen thread.files) && shownIn mode folder.path thread.kind
  Read → all seen thread.files && showsFolder mode folder.path

-- | A thread as one item, with the state of the GitHub issue or pull request it is about, if any,
--   and, while that pull request asks me for a review, its description and comments and reviews in
--   time order among the mails, leaving out those a mail of the thread shows.
mailItem ∷ Options → Links → Folder → Thread → Item
mailItem opts linkMode folder MkThread{files, ref, messageIds} =
  MkItem
    { key = "mail:" <> toText (takeWhile (/= ':') (takeFileName (last files)))
    , version = ""
    , open = do
        now ← getZonedTime
        mails ← forM files \file → do
          shown ←
            parseMail . decodeUtf8
              <$> readProcessStdout_ (Process.proc "mshow" ["-n", "-A", "text/html:text/plain", "-h", "from:to:cc:date:subject", file])
          maybe shown (\sent → withDate now sent shown) <$> sentAt file
        unsubscribeUrl ← asum <$> traverse unsubscribeUrlOf (reverse (toList files))
        let short = shortenThread mails
        (status, request) ← maybe (pure (Nothing, Nothing)) fetchState ref
        let (link, details) = splitAt 1 (maybe [] (`statusRows` status) ref)
            rows = foldMap (reviewRows now) request <> link <> [authorRow s.author | Just s ← [status]] <> details
            reviews = foldMap (reviewTypst now messageIds) request
        body ←
          threadTypst
            rows
            (last mails)
            (maybe (toList mails) fst short)
            reviews
            (snd <$> short)
        whole ← forM short \_ → threadTypst rows (last mails) (toList mails) reviews Nothing
        full ← Text.intercalate "\n\n" <$> traverse mailText (toList mails)
        let urls = links full
            named = anchors full
            label n url = show n <> ". " <> maybe url (\anchor → anchor <> " — " <> url) (Map.lookup url named)
            linked = case linkMode of
              Clickable → id
              Listed → numberLinks urls
            shown = linked body
        pure
          ( shown
          , mailActions opts folder files unsubscribeUrl
              <> fromList [("Auf GitHub öffnen", Run (openUrl (refUrl r))) | Just r ← [ref], Listed ← [linkMode]]
              <> fromList [("Ganz lesen", Display (linked w)) | Just w ← [whole]]
              <> fromList
                [ ( "Links"
                  , Search
                      (shown <> "\n\nWelcher Link?")
                      (fromList [(label n url, Run (openUrl url)) | (n, url) ← zip [1 ∷ Int ..] urls])
                  )
                | not (null urls)
                , Listed ← [linkMode]
                ]
          )
    }

-- | Group date-sorted mails into threads by mthread's output: each thread oldest first, the
--   threads ordered by their oldest mail. Every mail ends up in exactly one thread: mthread
--   prints only one of several mails with the same Message-ID, so the others join its thread.
threads ∷ Map FilePath Text → [FilePath] → Text → [NonEmpty FilePath]
threads messageIdOf sorted threaded = sortOn (position . head) (mapMaybe (nonEmpty . sortOn position) (Map.elems grouped))
 where
  positions = Map.fromList (zip sorted [0 ∷ Int ..])
  position file = Map.findWithDefault maxBound file positions
  groups =
    [ [toString line | raw ← toList block, let line = Text.strip raw, not (Text.null line), not ("<" `Text.isPrefixOf` line)]
    | block ← NonEmpty.groupBy (\_ next → " " `Text.isPrefixOf` next) (lines threaded)
    ]
  numbered = zip [0 ∷ Int ..] groups
  threadOfId =
    Map.fromList
      [(messageId, index) | (index, files) ← numbered, file ← files, Just messageId ← [Map.lookup file messageIdOf]]
  printed = Set.fromList (concat groups)
  grouped =
    Map.fromListWith (<>) $
      numbered
        <> [ (fromMaybe fresh (Map.lookup file messageIdOf >>= (`Map.lookup` threadOfId)), [file])
           | (fresh, file) ← zip [length groups ..] (filter (`Set.notMember` printed) sorted)
           ]

-- | One header's value for each mail, read from the output of @mhdr -H … -h <header>@.
headerValues ∷ Text → Map FilePath Text
headerValues output =
  Map.fromList
    [ (toString file, Text.drop 1 rest)
    | line ← lines output
    , let (file, rest) = Text.breakOn "\t" line
    , not (Text.null rest)
    ]

-- | Whether a mail file has the seen flag in its maildir name.
seen ∷ FilePath → Bool
seen file = 'S' `elem` drop 3 (dropWhile (/= ':') (takeFileName file))

-- | The GitHub one-click unsubscribe URL of a mail, if it has one.
unsubscribeUrlOf ∷ FilePath → IO (Maybe Text)
unsubscribeUrlOf file = do
  (code, header, _) ← readProcess (Process.proc "mhdr" ["-h", "list-unsubscribe", file])
  pure case code of
    ExitSuccess → githubUnsubscribe (decodeUtf8 header)
    _ → Nothing

-- | When a mail was sent, in the local time zone at that moment; 'Nothing' when its Date
--   header is missing or unreadable.
sentAt ∷ FilePath → IO (Maybe ZonedTime)
sentAt file = do
  (_, out, _) ← readProcess (Process.proc "mhdr" ["-D", "-h", "date", file])
  traverse
    (utcToLocalZonedTime . posixSecondsToUTCTime . fromInteger)
    (readMaybe (toString (Text.strip (decodeUtf8 out))))

-- | Split mshow's output (without @-N@) into the header fields and the body parts. Every
--   part starts with a marker line such as @--- --- 2: text/html … render="…" ---@; parts
--   rendered through MAILFILTER are Markdown. GitHub's notification footer is left out and runs of
--   blank lines are reduced to one.
parseMail ∷ Text → Mail
parseMail shown = MkMail{headers = mapMaybe field headerLines, parts = go Plain [] bodyLines, sent = Nothing}
 where
  (headerLines, bodyLines) = break Text.null (Text.lines shown)
  field line = case Text.breakOn ": " line of
    (name, value) | not (Text.null value) → Just (name, Text.drop 2 value)
    _ → Nothing
  go format acc = \case
    [] → part format acc
    line : rest
      | marker line → part format acc <> go (if "render=" `Text.isInfixOf` line then Markdown else Plain) [] rest
      | otherwise → go format (line : acc) rest
  part format acc =
    [ MkPart format body
    | let body = Text.strip (Text.unlines (squeezeBlank (withoutGithubFooter (reverse acc))))
    , not (Text.null body)
    ]
  marker line =
    let (number, rest) = Text.span isDigit (dropLevels line)
     in "--- " `Text.isPrefixOf` line && not (Text.null number) && ": " `Text.isPrefixOf` rest
  dropLevels line = maybe line dropLevels (Text.stripPrefix "--- " line)

-- | The mail sent at the given time, its Date field showing that time relative to now.
withDate ∷ ZonedTime → ZonedTime → Mail → Mail
withDate now sent mail =
  MkMail
    { headers = [(name, if name == "Date" then shortDate now sent else value) | (name, value) ← mail.headers]
    , parts = mail.parts
    , sent = Just (zonedTimeToUTC sent)
    }

-- | The lines of a body part without the footer GitHub puts under its notifications: everything
--   from the last line that is just “—” on, when the rest says why the mail was sent and has a
--   GitHub Message-ID, either possibly wrapped across lines.
withoutGithubFooter ∷ [Text] → [Text]
withoutGithubFooter ls = case break ((== "—") . Text.strip) (reverse ls) of
  (footer, _ : body)
    | let squashed = Text.filter (not . isSpace) (Text.concat (reverse footer))
    , all (`Text.isInfixOf` squashed) ["Youarereceivingthisbecause", "@github.com"] →
        reverse body
  _ → ls

-- | The lines with every run of blank lines, those holding only white space, reduced to one empty line.
squeezeBlank ∷ [Text] → [Text]
squeezeBlank =
  concatMap (\run → if Text.all isSpace (NonEmpty.head run) then [""] else toList run)
    . NonEmpty.groupWith (Text.all isSpace)

-- | The whole mail for reading in full, link targets kept readable.
mailText ∷ Mail → IO Text
mailText mail = do
  parts ← traverse partText mail.parts
  pure (Text.intercalate "\n\n" (Text.intercalate "\n" [name <> ": " <> value | (name, value) ← mail.headers] : parts))
 where
  partText part = case part.format of
    Plain → pure part.text
    Markdown → maybe part.text Text.strip <$> fromMarkdown ["-t", "plain", "--reference-links"] part.text

-- | The distinct http(s) URLs in a text, in order of appearance.
links ∷ Text → [Text]
links = ordNub . mapMaybe (urlAt . snd . Text.breakOn "http") . Text.split (\c → isSpace c || c `elem` ("<>\"" ∷ String))

-- | The anchor text of each URL in pandoc's reference-link lines (@[text]: url@), the first one
--   per URL. Numbered references, written when an anchor text is reused, give no anchor.
anchors ∷ Text → Map Text Text
anchors t =
  Map.fromListWith
    (\_ old → old)
    [ (url, anchor)
    | line ← lines t
    , Just rest ← [Text.stripPrefix "[" (Text.strip line)]
    , let (anchor, target) = Text.breakOn "]: " rest
    , not (Text.all isDigit anchor)
    , Just url ← [urlAt (Text.drop 3 target)]
    , anchor /= url
    ]

-- | The given typst with links in blue and underlined, each link to one of the URLs followed by the
--   URL's position in the list, counting from 1, e.g. “ [3]”.
numberLinks ∷ [Text] → Text → Text
numberLinks urls typst =
  Text.unlines
    [ "#let linkNumbers = ("
        <> Text.intercalate ", " [typstLiteral url <> ": " <> show n | (n, url) ← zip [1 ∷ Int ..] urls]
        <> ")"
    , "#show link: set text(fill: rgb(\"#2040ff\"))"
    , "#show link: underline"
    , "#show link: it => if type(it.dest) == str and it.dest in linkNumbers { it; \" [\" + str(linkNumbers.at(it.dest)) + \"]\" } else { it }"
    ]
    <> typst

-- | Start the desktop's default handler for a URL in its own session, without waiting for it.
openUrl ∷ Text → IO ()
openUrl url =
  void
    ( startProcess
        ( setNewSession
            True
            (setStdin nullStream (setStdout nullStream (setStderr nullStream (Process.proc "xdg-open" [toString url]))))
        )
    )

-- | A mail's body lines with the format of their part.
tagged ∷ Mail → [(Format, Text)]
tagged mail = [(part.format, line) | part ← mail.parts, line ← Text.lines part.text]

-- | A mail's body lines without quoted history: everything from an attribution line such as
--   “… wrote:” on, and lines starting with @>@.
stripped ∷ Mail → [(Format, Text)]
stripped = filter (not . (">" `Text.isPrefixOf`) . snd) . takeWhile (not . attribution . snd) . tagged
 where
  attribution line = any (`Text.isSuffixOf` Text.stripEnd line) ["wrote:", "schrieb:"]

-- | Body lines back into parts, adjacent lines of one format together.
regroup ∷ [(Format, Text)] → [Part]
regroup = fmap (\run → MkPart (fst (NonEmpty.head run)) (Text.unlines (toList (snd <$> run)))) . NonEmpty.groupWith fst

-- | The thread's mails without quoted history, and how many lines that hid. 'Nothing' when no
--   mail quotes anything.
shortenThread ∷ NonEmpty Mail → Maybe ([Mail], Int)
shortenThread mails
  | removed == 0 = Nothing
  | otherwise = Just (kept, removed)
 where
  kept = [MkMail mail.headers (regroup (stripped mail)) mail.sent | mail ← toList mails]
  removed = sum (length . tagged <$> mails) - sum (length . tagged <$> kept)

-- | Typst for a thread: the newest mail's header table, then the shown mails and the given blocks in
--   time order, those without a time first (each mail introduced by sender and date when there is more
--   than one entry), and a marker when quoted lines were hidden. The header table gets the given extra rows.
threadTypst ∷ [(Text, Text)] → Mail → [Mail] → [(Maybe UTCTime, Text)] → Maybe Int → IO Text
threadTypst rows newest shown blocks cut = do
  bodies ← forM shown \mail → (mail.sent,) . (byline mail <>) <$> traverse partTypst mail.parts
  pure . Text.intercalate "\n\n" $
    [ Text.unlines
        [ "#let horizontalrule = line(length: 100%)"
        , "#show figure.where(kind: table): it => { set align(start); it.body.body }"
        , "#set table(stroke: none)"
        , "#set table.hline(stroke: none)"
        ]
    , headerTypst newest.headers rows
    ]
      <> concatMap snd (sortOn fst (bodies <> fmap (second one) blocks))
      <> [typstText ("[… " <> show n <> " zitierte Zeilen ausgeblendet]") | n ← toList cut]
 where
  byline mail =
    [ "#strong(" <> typstLiteral (field "From") <> ") " <> typstText (field "Date")
    | length shown + length blocks > 1
    , let field name = fromMaybe "" (lookup name mail.headers)
    ]

-- | Typst for one part: plain text literally, Markdown converted by pandoc (literally when
--   that fails).
partTypst ∷ Part → IO Text
partTypst part = case part.format of
  Plain → pure (plainTypst part.text)
  Markdown → fromMaybe (typstText part.text) <$> fromMarkdown ["-t", "typst"] part.text

-- | A Markdown part converted by pandoc with the given output options, through the mail filter when
--   INBOX_PANDOC_FILTER names one; 'Nothing' when pandoc fails.
fromMarkdown ∷ [String] → Text → IO (Maybe Text)
fromMarkdown options markdown = do
  filterOptions ← maybe [] (\path → ["--lua-filter=" <> path]) <$> lookupEnv "INBOX_PANDOC_FILTER"
  readProcess
    ( setStdin
        (byteStringInput (encodeUtf8 markdown))
        (Process.proc "pandoc" (["-f", "gfm", "--wrap=none"] <> filterOptions <> options))
    )
    <&> \case
      (ExitSuccess, out, _) → Just (decodeUtf8 out)
      _ → Nothing

-- | What can be done with mails of one folder, handled together; a task is made from the last one.
mailActions ∷ Options → Folder → NonEmpty FilePath → Maybe Text → Seq (Text, Action)
mailActions opts folder files unsubscribeUrl =
  fromList $
    [ ("Archivieren", resolved archive)
    , ("Später lesen", resolved (move readLater))
    ,
      ( "Aufgabe"
      , Ask "Notiz zur Aufgabe (leer: keine)" "" \note →
          Right (resolved \now → mailTask (last now) >>= createTask opts . withNote note >> archive now)
      )
    ]
      <> [("Abbestellen", resolved \now → unsubscribe url >> archive now) | url ← toList unsubscribeUrl]
      <> [ ("Spam", resolved (move folder.spam))
         , ("Löschen", Choose "Wirklich löschen?" (one ("Löschen", resolved (traverse_ removeFile))))
         ]
 where
  resolved act = Act (traverse currentFile files >>= act)
  move target = refile target . toList
  archive = move folder.archive

-- | Where a listed mail's file is now. Its name up to the first @:@ stays when mbsync or another
--   client changes its flags or moves it from @new@ to @cur@; a mail that has left its folder fails.
currentFile ∷ FilePath → IO FilePath
currentFile file = do
  let folder = takeDirectory (takeDirectory file)
      unique = takeWhile (/= ':') (takeFileName file)
  found ← forM ["cur", "new"] \sub →
    fmap ((folder </> sub) </>) . filter ((== unique) . takeWhile (/= ':')) <$> listDirectory (folder </> sub)
  case concat found of
    now : _ → pure now
    [] → fail (file <> ": nicht mehr vorhanden")

-- | Mark mails seen and move them into another folder.
refile ∷ FilePath → [FilePath] → IO ()
refile target files = do
  flagged ←
    readProcessStdout_
      (setStdin (byteStringInput (encodeUtf8 (unlines (toText <$> files)))) (Process.proc "mflag" ["-S", "-v"]))
  runProcess_ (setStdin (byteStringInput flagged) (Process.proc "mrefile" [maildir </> target]))

-- | The one-click unsubscribe URL of a GitHub notification, from its List-Unsubscribe header.
githubUnsubscribe ∷ Text → Maybe Text
githubUnsubscribe =
  find ("https://github.com/notifications/unsubscribe/one-click/" `Text.isPrefixOf`)
    . fmap (Text.dropAround (\c → c == '<' || c == '>' || isSpace c))
    . Text.splitOn ","

-- | Unsubscribe with an RFC 8058 one-click POST.
unsubscribe ∷ Text → IO ()
unsubscribe url = void $ post (toString url) ["List-Unsubscribe" := ("One-Click" ∷ Text)]

maildir, readLater ∷ FilePath
maildir = "/home/maralorn/Maildir"
readLater = "hera/Move/readlater"
