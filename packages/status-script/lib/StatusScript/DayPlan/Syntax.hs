module StatusScript.DayPlan.Syntax
  ( BucketRef (..)
  , ProjectRef (..)
  , IssueRef (..)
  , Source (..)
  , Single (..)
  , Entry (..)
  , SourceLine (..)
  , Line (..)
  , Document (..)
  , parseDocument
  , renderDocument
  , parseWindow
  , parseIssueRef
  , windowText
  , itemText
  , entryRef
  , singleKey
  , parseSingle
  , weekdayNames
  )
where

import Data.Char (isDigit, isSpace)
import Data.Text qualified as Text
import Data.Time (DayOfWeek (..), TimeOfDay (..), defaultTimeLocale, formatTime, makeTimeOfDayValid, midnight)
import Relude

data BucketRef = MkBucketRef {project ∷ Int, view ∷ Int, bucket ∷ Int}
  deriving stock (Eq, Ord, Show)

data ProjectRef = MkProjectRef {owner ∷ Text, number ∷ Int}
  deriving stock (Eq, Ord, Show)

data IssueRef = MkIssueRef {owner ∷ Text, repo ∷ Text, number ∷ Int}
  deriving stock (Eq, Ord, Show)

-- | Something whose open items are looked up when the plan is shown.
data Source
  = -- | Due, not completed dailies carrying the tag of this name.
    HabiticaTag Text
  | -- | Open tasks of the bucket, in bucket order.
    VikunjaBucket BucketRef
  | -- | Open issues assigned to the user with project status ToDo or In Progress.
    GitHubProject ProjectRef
  deriving stock (Eq, Ord, Show)

-- | A single planned task.
data Single
  = VikunjaTask Int
  | -- | The todo's id.
    HabiticaTodo Text
  | GitHubIssue IssueRef
  deriving stock (Eq, Ord, Show)

data Entry = Single Single | Live Source
  deriving stock (Eq, Ord, Show)

-- | One line of a plan or templates file, as written.
data SourceLine = MkSourceLine
  { number ∷ Int
  -- ^ 1-based, for problem messages and edits.
  , raw ∷ Text
  -- ^ The line verbatim; rendering writes it back unchanged.
  , line ∷ Line
  }
  deriving stock (Eq, Show)

data Line
  = -- | Empty or a @#@ comment.
    Blank
  | -- | @= name@ or @= name: Mo Di@.
    TemplateLine Text [DayOfWeek]
  | -- | Block header; 'Nothing' means start or end of day.
    WindowLine (Maybe TimeOfDay) (Maybe TimeOfDay)
  | -- | A ref and its label (rest of the line, stripped).
    ItemLine Entry Text
  | -- | Why the line was not understood.
    Unparsed Text
  deriving stock (Eq, Show)

newtype Document = MkDocument [SourceLine]
  deriving stock (Eq, Show)

parseDocument ∷ Text → Document
parseDocument = MkDocument . zipWith (\number raw → MkSourceLine{number, raw, line = parseLine raw}) [1 ..] . lines

renderDocument ∷ Document → Text
renderDocument (MkDocument ls) = unlines ((.raw) <$> ls)

-- | German two-letter weekday names, Monday first, for parsing and display.
weekdayNames ∷ [(Text, DayOfWeek)]
weekdayNames =
  [ ("Mo", Monday)
  , ("Di", Tuesday)
  , ("Mi", Wednesday)
  , ("Do", Thursday)
  , ("Fr", Friday)
  , ("Sa", Saturday)
  , ("So", Sunday)
  ]

parseLine ∷ Text → Line
parseLine raw
  | Text.null stripped || "#" `Text.isPrefixOf` stripped = Blank
  | Just rest ← Text.stripPrefix "=" stripped = parseTemplate (Text.strip rest)
  | Just (start, end) ← parseWindow stripped = WindowLine start end
  | looksLikeWindow = Unparsed "Ungültiges Zeitfenster"
  | otherwise = parseItem stripped
 where
  stripped = Text.strip raw
  looksLikeWindow = "-" `Text.isInfixOf` stripped && Text.all (`elem` ("0123456789:- " ∷ String)) stripped

parseTemplate ∷ Text → Line
parseTemplate rest
  | Text.null name = Unparsed "Vorlage ohne Namen"
  | otherwise = maybe (Unparsed "Unbekannter Wochentag") (TemplateLine name) (traverse weekday (words days))
 where
  (nameRaw, daysRaw) = Text.breakOn ":" rest
  name = Text.strip nameRaw
  days = Text.drop 1 daysRaw
  weekday word = snd <$> find ((== Text.toLower word) . Text.toLower . fst) weekdayNames

parseItem ∷ Text → Line
parseItem stripped
  | Just tag ← Text.stripPrefix "habitica-tag:" stripped
  , not (Text.null (Text.strip tag)) =
      ItemLine (Live (HabiticaTag (Text.strip tag))) (Text.strip tag)
  | otherwise = case Text.breakOn ":" word of
      (prefix, value)
        | prefix `elem` knownPrefixes → maybe invalid (`ItemLine` label) (entry prefix (Text.drop 1 value))
      _ → Unparsed "Unbekannte Zeile"
 where
  (word, labelRaw) = Text.break isSpace stripped
  label = Text.strip labelRaw
  invalid = Unparsed "Ungültige Referenz"
  knownPrefixes = ["vikunja", "vikunja-bucket", "habitica", "github", "github-project", "habitica-tag"]
  entry ∷ Text → Text → Maybe Entry
  entry = \case
    "vikunja-bucket" → \value → case traverse parseNat (Text.splitOn "/" value) of
      Just [project, view, bucket] → Just (Live (VikunjaBucket MkBucketRef{project, view, bucket}))
      _ → Nothing
    "github-project" → \value → case Text.splitOn "/" value of
      [owner, number] | not (Text.null owner) → Live . GitHubProject . MkProjectRef owner <$> parseNat number
      _ → Nothing
    prefix → fmap Single . singleRef prefix

parseNat ∷ Text → Maybe Int
parseNat t = do
  guard (not (Text.null t) && Text.all isDigit t)
  n ← readMaybe @Integer (toString t)
  guard (n <= toInteger (maxBound ∷ Int))
  pure (fromInteger n)

-- | @owner/repo#42@
parseIssueRef ∷ Text → Maybe IssueRef
parseIssueRef t = do
  let (path, hash) = Text.breakOn "#" t
  number ← parseNat (Text.drop 1 hash)
  [owner, repo] ← Just (Text.splitOn "/" path)
  guard (not (Text.null owner || Text.null repo))
  pure MkIssueRef{owner, repo, number}

-- | @07:00-09:00@, @-12:00@, @13:00-@ and @-@. A start not before the end is rejected.
parseWindow ∷ Text → Maybe (Maybe TimeOfDay, Maybe TimeOfDay)
parseWindow t = do
  let (startText, rest) = Text.breakOn "-" (Text.strip t)
  endText ← Text.stripPrefix "-" rest
  start ← optionalTime startText
  end ← optionalTime endText
  case (start, end) of
    (_, Just e) | fromMaybe midnight start >= e → Nothing
    _ → Just (start, end)
 where
  optionalTime x
    | Text.null (Text.strip x) = Just Nothing
    | otherwise = Just <$> parseTime (Text.strip x)

parseTime ∷ Text → Maybe TimeOfDay
parseTime t = do
  let (h, m) = Text.breakOn ":" t
  minutes ← Text.stripPrefix ":" m
  guard (Text.length h `elem` [1, 2] && Text.length minutes == 2)
  hours ← parseNat h
  mins ← parseNat minutes
  makeTimeOfDayValid hours mins 0

-- | The header inbox writes.
windowText ∷ Maybe TimeOfDay → Maybe TimeOfDay → Text
windowText start end = case (start, end) of
  (Nothing, Nothing) → "-"
  _ → maybe "" clock start <> "-" <> maybe "" clock end
 where
  clock = toText . formatTime defaultTimeLocale "%H:%M"

-- | The item line inbox writes: indentation, ref and label.
itemText ∷ Entry → Text → Text
itemText entry label = case entry of
  Live (HabiticaTag tag) → "  habitica-tag:" <> tag
  _ → "  " <> entryRef entry <> (if Text.null cleaned then "" else " " <> cleaned)
 where
  cleaned = Text.strip (Text.map (\c → if c == '\n' || c == '\r' then ' ' else c) label)

entryRef ∷ Entry → Text
entryRef = \case
  Single single → singleKey single
  Live (HabiticaTag tag) → "habitica-tag:" <> tag
  Live (VikunjaBucket MkBucketRef{project, view, bucket}) →
    "vikunja-bucket:" <> Text.intercalate "/" (show <$> [project, view, bucket])
  Live (GitHubProject MkProjectRef{owner, number}) → "github-project:" <> owner <> "/" <> show number

-- | @vikunja:12@, @habitica:\<id\>@, @github:owner/repo#3@; also the ref syntax in files.
singleKey ∷ Single → Text
singleKey = \case
  VikunjaTask n → "vikunja:" <> show n
  HabiticaTodo todoId → "habitica:" <> todoId
  GitHubIssue MkIssueRef{owner, repo, number} → "github:" <> owner <> "/" <> repo <> "#" <> show number

-- | The inverse of 'singleKey'.
parseSingle ∷ Text → Maybe Single
parseSingle key = singleRef prefix (Text.drop 1 value)
 where
  (prefix, value) = Text.breakOn ":" key

-- | The value of a 'singleKey' after its prefix.
singleRef ∷ Text → Text → Maybe Single
singleRef = \case
  "vikunja" → fmap VikunjaTask . parseNat
  "habitica" → \value → HabiticaTodo value <$ guard (not (Text.null value))
  "github" → fmap GitHubIssue . parseIssueRef
  _ → const Nothing
