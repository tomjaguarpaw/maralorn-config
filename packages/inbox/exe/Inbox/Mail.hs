-- | Folders of the local Maildir as queues. Most actions only change the Maildir, and mbsync carries
--   those changes to the server; “Aufgabe” creates a task in Vikunja and “Abbestellen” sends an
--   unsubscribe request, both over HTTP.
module Inbox.Mail (Folder (..), Links (..), Pass (..), mailQueue) where

import Bluefin.Dialog (typstString)
import Data.Char (isDigit, isSpace)
import Data.List (lookup)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time
  ( DayOfWeek (..)
  , LocalTime (..)
  , ZonedTime
  , dayOfWeek
  , defaultTimeLocale
  , diffDays
  , diffUTCTime
  , formatTime
  , getZonedTime
  , toGregorian
  , utcToLocalZonedTime
  , zonedTimeToLocalTime
  , zonedTimeToUTC
  )
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Inbox (Action (..), Item (..), Queue (..), typstText)
import Inbox.GitHub (Ref, fetchStatus, githubRef, refUrl, statusTypst)
import Inbox.WorkMode (WorkMode)
import Network.Wreq (FormParam ((:=)), Options, post)
import Relude
import System.Directory (removeFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeFileName, (</>))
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
import Vikunja (NewTask (..), createTask, mailTask)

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

-- | Which threads of a folder a queue offers.
data Pass
  = -- | Threads with at least one mail without the seen flag.
    Unread
  | -- | Threads whose mails all have the seen flag.
    Read
  deriving stock (Eq, Show)

-- | A mail as mshow shows it.
data Mail = MkMail
  { headers ∷ [(Text, Text)]
  -- ^ The shown header fields in mshow's order, e.g. @("From", "Alice <alice@example.org>")@.
  , parts ∷ [Part]
  -- ^ The shown body parts in order.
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
  = -- | The browser frontend: links in the mail can be clicked.
    Clickable
  | -- | The terminal frontend: a “Links” action lists the mail's links and opens the chosen one.
    Listed

-- | The threads of a folder in one pass, ordered by their oldest mail.
mailQueue ∷ Options → Links → Pass → Folder → Queue
mailQueue opts linkMode selection folder =
  MkQueue
    { name =
        folder.name <> case selection of
          Unread → " (ungelesen)"
          Read → " (gelesen)"
    , fetch = do
        listed ← readProcessStdout_ (Process.proc "mlist" [maildir </> folder.path])
        sorted ← readProcessStdout_ (setStdin (byteStringInput listed) (Process.proc "msort" ["-d"]))
        threaded ← readProcessStdout_ (setStdin (byteStringInput sorted) (Process.proc "mthread" []))
        (_, ids, _) ← readProcess (setStdin (byteStringInput sorted) (Process.proc "mhdr" ["-H", "-M", "-h", "message-id"]))
        let messageIdOf = messageIds (decodeUtf8 ids)
            refOf thread = asum (githubRef <$> reverse (mapMaybe (`Map.lookup` messageIdOf) (toList thread)))
            wanted thread = case selection of
              Unread → not (all seen thread)
              Read → all seen thread
        pure . fromList $
          (\thread → mailItem opts linkMode folder (refOf thread) thread)
            <$> filter wanted (threads messageIdOf (toString <$> lines (decodeUtf8 sorted)) (decodeUtf8 threaded))
    }

-- | A thread as one item, with the state of the GitHub issue or pull request it is about, if any.
mailItem ∷ Options → Links → Folder → Maybe Ref → NonEmpty FilePath → Item
mailItem opts linkMode folder ref files =
  MkItem
    { key = "mail:" <> toText (takeWhile (/= ':') (takeFileName (last files)))
    , open = do
        now ← getZonedTime
        mails ← forM files \file → do
          shown ←
            parseMail . decodeUtf8
              <$> readProcessStdout_ (Process.proc "mshow" ["-n", "-A", "text/html:text/plain", "-h", "from:to:cc:date:subject", file])
          maybe shown (\sent → withDate (shortDate now sent) shown) <$> sentAt file
        unsubscribeUrl ← asum <$> traverse unsubscribeUrlOf (reverse (toList files))
        let short = shortenThread mails
        body ← threadTypst (last mails) (maybe (toList mails) fst short) (snd <$> short)
        full ← Text.intercalate "\n\n" <$> traverse mailText (toList mails)
        status ← maybe (pure Nothing) (\r → fmap (statusTypst r) <$> fetchStatus r) ref
        let githubTypst r =
              Text.intercalate " · " $
                toList status
                  <> ["#link(\"" <> typstString (refUrl r) <> "\")[" <> typstText "Auf GitHub öffnen" <> "]" | Clickable ← [linkMode]]
        pure
          ( foldMap (<> "\n\n") (mfilter (not . Text.null) (githubTypst <$> ref)) <> body
          , mailActions opts folder files unsubscribeUrl
              <> fromList [("Auf GitHub öffnen", Update (openUrl (refUrl r))) | Just r ← [ref], Listed ← [linkMode]]
              <> fromList [("Ganz lesen", Display full) | isJust short]
              <> fromList
                [ ("Links", Choose "Welcher Link?" (fromList [(url, Update (openUrl url)) | url ← urls]))
                | let urls = links full
                , not (null urls)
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

-- | The Message-ID of each mail, read from the output of @mhdr -H -M -h message-id@.
messageIds ∷ Text → Map FilePath Text
messageIds output =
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
--   rendered through MAILFILTER are Markdown. GitHub's notification footer is left out.
parseMail ∷ Text → Mail
parseMail shown = MkMail{headers = mapMaybe field headerLines, parts = go Plain [] bodyLines}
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
  part format acc = [MkPart format body | let body = Text.strip (Text.unlines (withoutGithubFooter (reverse acc))), not (Text.null body)]
  marker line =
    let (number, rest) = Text.span isDigit (dropLevels line)
     in "--- " `Text.isPrefixOf` line && not (Text.null number) && ": " `Text.isPrefixOf` rest
  dropLevels line = maybe line dropLevels (Text.stripPrefix "--- " line)

-- | The mail with the given value in its Date field.
withDate ∷ Text → Mail → Mail
withDate date mail = MkMail [(name, if name == "Date" then date else value) | (name, value) ← mail.headers] mail.parts

-- | When a mail was sent, short and relative to now: “heute 14:07, vor 3 Stunden”,
--   “gestern 14:07”, otherwise “Mo 26.10. 14:07, vor 5 Tagen”, with the year when it is not the
--   current one. Days are counted between local dates.
shortDate ∷ ZonedTime → ZonedTime → Text
shortDate now sent = case diffDays (localDay nowLocal) day of
  0 → "heute " <> clock <> ", vor " <> ago
  1 → "gestern " <> clock
  days → weekday <> " " <> date <> " " <> clock <> ", vor " <> show days <> " Tagen"
 where
  nowLocal = zonedTimeToLocalTime now
  sentLocal = zonedTimeToLocalTime sent
  day = localDay sentLocal
  format f = toText (formatTime defaultTimeLocale f sentLocal)
  clock = format "%H:%M"
  date = format (if year day == year (localDay nowLocal) then "%d.%m." else "%d.%m.%Y")
  year d = let (y, _, _) = toGregorian d in y
  weekday = case dayOfWeek day of
    Monday → "Mo"
    Tuesday → "Di"
    Wednesday → "Mi"
    Thursday → "Do"
    Friday → "Fr"
    Saturday → "Sa"
    Sunday → "So"
  seconds = floor (diffUTCTime (zonedTimeToUTC now) (zonedTimeToUTC sent)) ∷ Integer
  ago
    | seconds >= 3600 = unit (seconds `div` 3600) "Stunde" "Stunden"
    | seconds >= 60 = unit (seconds `div` 60) "Minute" "Minuten"
    | otherwise = unit seconds "Sekunde" "Sekunden"
  unit n singular plural = show n <> " " <> if n == 1 then singular else plural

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

-- | The thread's mails without quoted history, cut to 'shownLines' lines in total: the newest
--   mail capped, older mails kept whole while they fit, the rest reduced to their headers; and
--   how many lines were cut. 'Nothing' when nothing would be cut.
shortenThread ∷ NonEmpty Mail → Maybe ([Mail], Int)
shortenThread mails
  | removed == 0 = Nothing
  | otherwise = Just (kept, removed)
 where
  newest = last mails
  newestLines = take shownLines (stripped newest)
  older budget = \case
    mail : rest
      | let ls = stripped mail
      , length ls <= budget →
          MkMail mail.headers (regroup ls) : older (budget - length ls) rest
    rest → [MkMail mail.headers [] | mail ← rest]
  kept =
    reverse (older (shownLines - length newestLines) (tail (NonEmpty.reverse mails)))
      <> [MkMail newest.headers (regroup newestLines)]
  removed = sum (length . tagged <$> mails) - sum (length . tagged <$> kept)

-- | Typst for a thread: the newest mail's header table, the shown mails oldest first (each
--   introduced by sender and date when several are shown), and a marker when lines were cut.
threadTypst ∷ Mail → [Mail] → Maybe Int → IO Text
threadTypst newest shown cut = do
  bodies ← forM shown \mail → (byline mail <>) <$> traverse partTypst mail.parts
  pure . Text.intercalate "\n\n" $
    ["#let horizontalrule = line(length: 100%)", headerTypst newest.headers]
      <> concat bodies
      <> [typstText ("[… " <> show n <> " Zeilen gekürzt]") | n ← toList cut]
 where
  byline mail =
    [ "#strong(" <> typstLiteral (field "From") <> ") " <> typstText (field "Date")
    | length shown > 1
    , let field name = fromMaybe "" (lookup name mail.headers)
    ]

-- | A typst string literal, for use in code.
typstLiteral ∷ Text → Text
typstLiteral t = "\"" <> typstString t <> "\""

-- | The subject in bold above a table of the other header fields, then a rule.
headerTypst ∷ [(Text, Text)] → Text
headerTypst headers =
  foldMap (\subject → "#strong(" <> typstLiteral subject <> ")\n") (lookup "Subject" headers)
    <> "#table(columns: 2, stroke: none, inset: (x: 0.5em, y: 0.2em)"
    <> foldMap
      (\(name, value) → ", strong(" <> typstLiteral (label name) <> "), " <> typstLiteral value)
      (filter ((/= "Subject") . fst) headers)
    <> ")\n#horizontalrule"
 where
  label name = fromMaybe name (lookup name [("From", "Von"), ("To", "An"), ("Date", "Datum")])

-- | Typst for one part: plain text literally, Markdown converted by pandoc (literally when
--   that fails).
partTypst ∷ Part → IO Text
partTypst part = case part.format of
  Plain → pure (plainTypst part.text)
  Markdown → fromMaybe (typstText part.text) <$> fromMarkdown ["-t", "typst"] part.text

-- | Typst that shows the text literally, with its http(s) URLs as links.
plainTypst ∷ Text → Text
plainTypst t = case Text.breakOn "http" t of
  (before, "") → literal before
  (before, rest)
    | Just url ← urlAt rest →
        literal before <> "#link(\"" <> typstString url <> "\")" <> plainTypst (Text.drop (Text.length url) rest)
    | otherwise → literal (before <> "http") <> plainTypst (Text.drop 4 rest)
 where
  literal s = if Text.null s then "" else typstText s

-- | The http(s) URL the text starts with, without trailing punctuation or unmatched closing brackets.
urlAt ∷ Text → Maybe Text
urlAt t = do
  scheme ← find (`Text.isPrefixOf` t) ["http://", "https://"]
  let url = trimEnd (Text.takeWhile (\c → not (isSpace c) && c `notElem` ("<>\"" ∷ String)) t)
  guard (Text.length url > Text.length scheme)
  pure url
 where
  trimEnd url = case Text.unsnoc url of
    Just (rest, c) | c `elem` (".,;:!?'\"" ∷ String) || unmatched c url → trimEnd rest
    _ → url
  unmatched c url = case lookup c [(')', '('), (']', '[')] of
    Just open → Text.count (Text.singleton c) url > Text.count (Text.singleton open) url
    Nothing → False

-- | A Markdown part converted by pandoc with the given output options; 'Nothing' when pandoc fails.
fromMarkdown ∷ [String] → Text → IO (Maybe Text)
fromMarkdown options markdown =
  readProcess
    (setStdin (byteStringInput (encodeUtf8 markdown)) (Process.proc "pandoc" (["-f", "gfm", "--wrap=none"] <> options)))
    <&> \case
      (ExitSuccess, out, _) → Just (decodeUtf8 out)
      _ → Nothing

-- | How many body lines a shortened thread shows.
shownLines ∷ Int
shownLines = 100

-- | What can be done with mails of one folder, handled together; a task is made from the last one.
mailActions ∷ Options → Folder → NonEmpty FilePath → Maybe Text → Seq (Text, Action)
mailActions opts folder files unsubscribeUrl =
  fromList $
    [ ("Archivieren", Act archive)
    , ("Später lesen", Act (move readLater))
    ,
      ( "Aufgabe"
      , Ask "Notiz zur Aufgabe (leer: keine)" "" \note →
          Right (Act (mailTask (last files) >>= createTask opts . withNote note >> archive))
      )
    ]
      <> [("Abbestellen", Act (unsubscribe url >> archive)) | url ← toList unsubscribeUrl]
      <> [ ("Spam", Act (move folder.spam))
         , ("Löschen", Choose "Wirklich löschen?" (one ("Löschen", Act (traverse_ removeFile (toList files)))))
         ]
 where
  move target = refile target (toList files)
  archive = move folder.archive

-- | Make a non-empty note the task's title and put the mail's title on top of the description.
withNote ∷ Text → NewTask → NewTask
withNote note NewTask{title, description}
  | Text.null note = NewTask{title, description}
  | otherwise = NewTask{title = note, description = title <> "\n<br>\n" <> description}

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
