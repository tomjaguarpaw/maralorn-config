module StatusScript.DayPlan
  ( BucketRef (..)
  , ProjectRef (..)
  , IssueRef (..)
  , Source (..)
  , Single (..)
  , Entry (..)
  , Document (..)
  , singleKey
  , parseSingle
  , PlannedItem (..)
  , Block (..)
  , Template (..)
  , DayPlan (..)
  , Problem (..)
  , templatesOf
  , dayPlanOf
  , dayTemplate
  , suggestedTemplate
  , orderedEntries
  , scheduledIn
  , chooseTemplate
  , appendBlock
  , addItem
  , moveItem
  , removeItem
  , removeBlock
  )
where

import Data.List (lookup)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Time (Day, DayOfWeek, TimeOfDay, dayOfWeek, midnight)
import Relude
import StatusScript.DayPlan.Syntax

-- | An item line of a block.
data PlannedItem = MkPlannedItem
  { line ∷ Int
  -- ^ Source line number.
  , entry ∷ Entry
  , label ∷ Text
  }
  deriving stock (Eq, Show)

-- | A block of a template or a day; the window is on the day it is used for.
data Block = MkBlock
  { from ∷ Maybe TimeOfDay
  -- ^ 'Nothing': midnight.
  , to ∷ Maybe TimeOfDay
  -- ^ Exclusive; 'Nothing': end of the day.
  , header ∷ Maybe Int
  -- ^ Line number of the header; 'Nothing' for the leading block without one.
  , items ∷ [PlannedItem]
  -- ^ In file order.
  }
  deriving stock (Eq, Show)

-- | A named set of blocks from the templates file, used on the days it is chosen for or default on.
data Template = MkTemplate
  { name ∷ Text
  , defaultOn ∷ [DayOfWeek]
  , blocks ∷ [Block]
  -- ^ Declaration order breaks ties.
  }
  deriving stock (Eq, Show)

-- | The parsed day file.
data DayPlan = MkDayPlan
  { template ∷ Maybe Text
  -- ^ The chosen template's name.
  , blocks ∷ [Block]
  -- ^ File order is declaration order.
  }
  deriving stock (Eq, Show)

-- | Something wrong in a file, shown instead of failing.
data Problem = MkProblem {file ∷ FilePath, line ∷ Maybe Int, message ∷ Text}
  deriving stock (Eq, Show)

-- | Group the lines into blocks. Items before the first header form a headerless block, kept only if
-- it has items. Template lines are ignored here.
groupBlocks ∷ FilePath → (Entry → Maybe Text) → [SourceLine] → ([Block], [Problem])
groupBlocks file reject sourceLines = (reverse (finish current done), reverse problems)
 where
  (done, current, problems) = foldl' step ([], leading, []) sourceLines
  leading = MkBlock{from = Nothing, to = Nothing, header = Nothing, items = []}
  finish block blocks = if isNothing block.header && null block.items then blocks else block : blocks
  problem sourceLine message = MkProblem{file, line = Just sourceLine.number, message}
  step (blocks, block, probs) sourceLine = case sourceLine.line of
    Blank → (blocks, block, probs)
    TemplateLine{} → (blocks, block, probs)
    WindowLine from to →
      (finish block blocks, MkBlock{from, to, header = Just sourceLine.number, items = []}, probs)
    ItemLine entry label → case reject entry of
      Just message → (blocks, block, problem sourceLine message : probs)
      Nothing →
        ( blocks
        , block{items = block.items <> [MkPlannedItem{line = sourceLine.number, entry, label}]}
        , probs
        )
    Unparsed message → (blocks, block, problem sourceLine message : probs)

rejectInTemplate ∷ Entry → Maybe Text
rejectInTemplate = \case
  Single _ → Just "Einzelne Aufgaben gehören in einen Tagesplan, nicht in die Vorlagen"
  Live _ → Nothing

rejectInDay ∷ Entry → Maybe Text
rejectInDay = \case
  Single _ → Nothing
  Live (VikunjaBucket _) → Nothing
  Live _ → Just "Diese Quelle gehört in die Vorlagen, nicht in einen Tagesplan"

-- | The templates of a templates file. A broken @=@ line drops its template; of two templates with
-- the same name the first wins.
templatesOf ∷ FilePath → Document → ([Template], [Problem])
templatesOf file (MkDocument sourceLines) = (templates, strayProblems <> concat sectionProblems <> duplicateProblems)
 where
  (strays, sections) = splitSections sourceLines
  problemAt number message = MkProblem{file, line = Just number, message}
  strayProblems = [problemAt l.number "Zeile vor der ersten Vorlage" | l ← strays, isContent l.line]
  results = section <$> sections
  sectionProblems = snd <$> results
  named = [(t, number) | (Just (t, number), _) ← results]
  (templates, duplicateProblems) = dedupe Set.empty named
  dedupe seen = \case
    [] → ([], [])
    ((t, number) : more)
      | t.name `Set.member` seen → second (problemAt number ("Vorlage doppelt: " <> t.name) :) (dedupe seen more)
      | otherwise → first (t :) (dedupe (Set.insert t.name seen) more)
  section (Left (number, message), _) = (Nothing, [problemAt number message])
  section (Right header, body) =
    let (blocks, problems) = groupBlocks file rejectInTemplate body
     in (Just (MkTemplate{name = header.name, defaultOn = header.days, blocks}, header.number), problems)
  isContent = \case
    Blank → False
    _ → True

data TemplateHeader = MkTemplateHeader {name ∷ Text, days ∷ [DayOfWeek], number ∷ Int}

-- | Sections start at each @=@ line; a broken one yields its line number and message, and its body is
-- skipped by the caller.
splitSections ∷ [SourceLine] → ([SourceLine], [(Either (Int, Text) TemplateHeader, [SourceLine])])
splitSections sourceLines = (strays, go rest)
 where
  (strays, rest) = break (isJust . header) sourceLines
  header l = case l.line of
    TemplateLine name days → Just (Right MkTemplateHeader{name, days, number = l.number})
    Unparsed message | "=" `Text.isPrefixOf` Text.strip l.raw → Just (Left (l.number, message))
    _ → Nothing
  go = \case
    (l : more)
      | Just h ← header l →
          let (body, after) = break (isJust . header) more
           in (h, body) : go after
    _ → []

-- | The day file's plan: its first template line and its blocks.
dayPlanOf ∷ FilePath → Document → (DayPlan, [Problem])
dayPlanOf file (MkDocument sourceLines) = (MkDayPlan{template = viaNonEmpty head (fst <$> templateLines), blocks}, extra <> problems)
 where
  (blocks, problems) = groupBlocks file rejectInDay sourceLines
  templateLines = [(name, l.number) | l ← sourceLines, TemplateLine name _ ← [l.line]]
  extra =
    [ MkProblem{file, line = Just number, message = "Weitere Vorlage, nur die erste gilt"}
    | (_, number) ← drop 1 templateLines
    ]

-- | The chosen template, else 'suggestedTemplate'; a chosen name matching no template is a problem in
-- the day file.
dayTemplate ∷ FilePath → [Template] → Day → DayPlan → (Maybe Template, [Problem])
dayTemplate file templates day plan = case plan.template of
  Just chosen
    | Just found ← find (\t → t.name == chosen) templates → (Just found, [])
    | otherwise →
        (suggestedTemplate templates day, [MkProblem{file, line = Nothing, message = "Unbekannte Vorlage: " <> chosen}])
  Nothing → (suggestedTemplate templates day, [])

-- | The first template whose 'defaultOn' has the day's weekday.
suggestedTemplate ∷ [Template] → Day → Maybe Template
suggestedTemplate templates day = find (\t → dayOfWeek day `elem` t.defaultOn) templates

-- | Entries of the blocks whose window contains the time: scheduled before template blocks;
--   within each layer earliest end first, then later start first, then declaration order.
orderedEntries ∷ Maybe Template → DayPlan → TimeOfDay → [Entry]
orderedEntries mtemplate plan t = foldMap layer [plan.blocks, foldMap (.blocks) mtemplate]
 where
  layer blocks = (.entry) <$> concatMap ((.items) . fst) (sortOn rank (filter (contains . fst) (zip blocks [0 ∷ Int ..])))
  contains block = fromMaybe midnight block.from <= t && maybe True (t <) block.to
  rank (block, index) = (isNothing block.to, block.to, Down (fromMaybe midnight block.from), index)

-- | The single tasks of the blocks not yet over at the time; 'Nothing' counts every block (a later day).
scheduledIn ∷ Maybe TimeOfDay → DayPlan → Set Single
scheduledIn mt plan =
  Set.fromList
    [ single
    | block ← plan.blocks
    , maybe True (\t → maybe True (t <) block.to) mt
    , item ← block.items
    , Single single ← [item.entry]
    ]

blank ∷ SourceLine
blank = MkSourceLine{number = 0, raw = "", line = Blank}

-- | Parsed lines for the text, as new lines (number 0).
newLines ∷ Text → [SourceLine]
newLines text = case parseDocument text of
  MkDocument ls → [MkSourceLine{number = 0, raw, line} | MkSourceLine{raw, line} ← ls]

insertAfter ∷ Maybe Int → [SourceLine] → [SourceLine] → [SourceLine]
insertAfter anchor new sourceLines = case anchor of
  Nothing → new <> sourceLines
  Just n → case break (\l → l.number == n) sourceLines of
    (before, hit : after) → before <> (hit : new) <> after
    (_, []) → sourceLines <> new

-- | Replace the first template line, else prepend one. This and the edit functions below locate
-- lines by number, so re-parse the document between edits.
chooseTemplate ∷ Text → Document → Document
chooseTemplate name (MkDocument sourceLines) = MkDocument case break isTemplate sourceLines of
  (before, hit : after) → before <> (chosen hit.number : after)
  (_, []) → chosen 0 : sourceLines
 where
  isTemplate l = case l.line of
    TemplateLine{} → True
    _ → False
  chosen number = MkSourceLine{number, raw = "= " <> name, line = TemplateLine name []}

-- | A blank line (unless one is already there) and the header, at the end.
appendBlock ∷ Maybe TimeOfDay → Maybe TimeOfDay → Document → Document
appendBlock from to (MkDocument sourceLines) =
  MkDocument (sourceLines <> spacer <> newLines (windowText from to))
 where
  spacer = case viaNonEmpty last sourceLines of
    Nothing → []
    Just l | Blank ← l.line → []
    Just _ → [blank]

-- | Add after the block's last line (header or item). The leading block takes it after its last
-- item, else after the first template line, else at the top.
addItem ∷ Block → Entry → Text → Document → Document
addItem block entry label (MkDocument sourceLines) =
  MkDocument (insertAfter anchor (newLines (itemText entry label)) sourceLines)
 where
  anchor = case (viaNonEmpty last ((.line) <$> block.items), block.header) of
    (Just lastItem, _) → Just lastItem
    (Nothing, Just header) → Just header
    (Nothing, Nothing) → viaNonEmpty head [l.number | l ← sourceLines, TemplateLine{} ← [l.line]]

-- | Move the item at index i to index j (0-based, clamped), reusing the block's item line slots.
moveItem ∷ Block → Int → Int → Document → Document
moveItem block i j (MkDocument sourceLines)
  | i < 0 || i >= length block.items = MkDocument sourceLines
  | otherwise = MkDocument (replaceSlot <$> sourceLines)
 where
  slots = (.line) <$> block.items
  contents = [(l.number, l) | l ← sourceLines]
  itemLines = mapMaybe (`lookup` contents) slots
  target = max 0 (min (length itemLines - 1) j)
  moved = case splitAt i itemLines of
    (before, hit : after) → let rest = before <> after in take target rest <> (hit : drop target rest)
    (_, []) → itemLines
  reassigned = zipWith (\n l → (n, MkSourceLine{number = n, raw = l.raw, line = l.line})) slots moved
  replaceSlot l = fromMaybe l (lookup l.number reassigned)

-- | Drops the item's line.
removeItem ∷ PlannedItem → Document → Document
removeItem item (MkDocument sourceLines) = MkDocument (filter (\l → l.number /= item.line) sourceLines)

-- | Drops the header and the item lines.
removeBlock ∷ Block → Document → Document
removeBlock block (MkDocument sourceLines) = MkDocument (filter (\l → l.number `notElem` gone) sourceLines)
 where
  gone = toList block.header <> ((.line) <$> block.items)
