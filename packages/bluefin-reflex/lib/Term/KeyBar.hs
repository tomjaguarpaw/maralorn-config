module Term.KeyBar (Chip (..), layoutBar, renderBar) where

import Data.Char (isMark)
import Data.Text qualified as Text
import Relude

-- | One key-bar entry: the key shown in its badge and its label, already wrapped to lines.
data Chip = MkChip
  { key ∷ Text
  , label ∷ [Text]
  }
  deriving stock (Eq, Show)

-- | Flow @(key, label)@ entries into rows that fit @width@ cells, in order.
--
-- >>> layoutBar 30 [("A", "Archive"), ("D", "Delete"), ("S", "Skip")]
-- [[MkChip {key = "A", label = ["ARCHIVE"]},MkChip {key = "D", label = ["DELETE"]}],[MkChip {key = "S", label = ["SKIP"]}]]
--
-- >>> layoutBar 16 [("M", "Move to the inbox folder")]
-- [[MkChip {key = "M", label = ["MOVE TO","THE INBOX","FOLDER"]}]]
--
-- >>> layoutBar 30 [("A", "Archive\n  now")]
-- [[MkChip {key = "A", label = ["ARCHIVE NOW"]}]]
layoutBar ∷ Int → [(Text, Text)] → [[Chip]]
layoutBar = \width entries →
  let labelMax = max 1 (width - chromeWidth)
      chips = [MkChip k (wrapLabel labelMax (Text.toUpper l)) | (k, l) ← entries]
      place rows chip = case rows of
        (row : rest)
          | rowWidth row + 1 + chipWidth chip <= width → (row <> [chip]) : rest
        _ → [chip] : rows
   in reverse (foldl' place [] chips)

-- | Cells a chip needs besides its label: key badge, padding and cap.
chromeWidth ∷ Int
chromeWidth = 6

labelWidth ∷ Chip → Int
labelWidth = \chip → foldr (max . cellWidth) 0 chip.label

chipWidth ∷ Chip → Int
chipWidth = \chip → labelWidth chip + chromeWidth

rowWidth ∷ [Chip] → Int
rowWidth = \row → sum (chipWidth <$> row) + max 0 (length row - 1)

-- | Terminal cells the text takes, counting combining marks as zero width.
cellWidth ∷ Text → Int
cellWidth = Text.length . Text.filter (not . isMark)

wrapLabel ∷ Int → Text → [Text]
wrapLabel = \maxWidth label →
  let ws = Text.words label
      oneLine = Text.unwords ws
      step (done, current) word
        | Text.null current = (done, word)
        | cellWidth current + 1 + cellWidth word <= maxWidth = (done, current <> " " <> word)
        | otherwise = (current : done, word)
      finish (done, current) = reverse (current : done)
   in if cellWidth oneLine <= maxWidth
        then [oneLine]
        else finish (foldl' step ([], "") (concatMap (Text.chunksOf maxWidth) ws))

-- | Terminal lines (with SGR colour escapes) for the laid-out rows.
renderBar ∷ [[Chip]] → [Text]
renderBar = concatMap renderRow

renderRow ∷ [Chip] → [Text]
renderRow = \row →
  let height = foldr (max . length . (.label)) 0 row
   in [Text.intercalate (reset <> " ") (renderLine i <$> row) <> reset | i ← [0 .. height - 1]]

renderLine ∷ Int → Chip → Text
renderLine = \i chip →
  let width = labelWidth chip
      keyCell = if i == 0 then " " <> chip.key <> " " else "   "
      text = fromMaybe "" (chip.label !!? i)
   in keySgr <> keyCell <> labelSgr <> " " <> text <> Text.replicate (width - cellWidth text) " " <> " " <> capSgr <> "\xE0B4"

keySgr, labelSgr, capSgr, reset ∷ Text
keySgr = "\ESC[0;1;38;2;11;20;34;48;2;224;231;255m"
labelSgr = "\ESC[0;1;38;2;255;255;255;48;2;26;47;176m"
capSgr = "\ESC[0;38;2;26;47;176m"
reset = "\ESC[0m"
