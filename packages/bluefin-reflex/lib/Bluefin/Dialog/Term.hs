module Bluefin.Dialog.Term (runTermDialog) where

import Bluefin.Compound (Handle)
import Bluefin.Dialog
import Bluefin.Dialog.Definition (Input (..))
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Internal qualified as Internal
import Bluefin.Reflex (ReflexAction (MkReflexAction), performEffEvent, reflex, withReflex)
import Bluefin.Reflex.Headless (runReflexHeadless)
import Bluefin.Reflex.Widget (Widget (..), hideOnFire, runWidget')
import Control.Arrow.Operational (runKleisliProgram)
import Control.Concurrent.Async (race, race_, waitSTM, withAsync)
import Control.Concurrent.STM (TChan, check, newTChanIO, orElse, readTChan, tryReadTChan, writeTChan)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum, toLower, toUpper)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Reflex
import Relude hiding (Handle)
import System.Console.ANSI (clearScreen, setCursorPosition)
import System.Console.Haskeline
  ( completeWord
  , defaultSettings
  , getInputLineWithInitial
  , runInputT
  , setComplete
  , simpleCompletion
  )
import System.Exit (ExitCode (..))
import System.IO (hClose)
import System.Process.Typed (byteStringInput, proc, readProcessStdout, runProcess_, setStdin)
import Term.Image (placeImage, pngHeight, showImage)
import Term.Key (Key (..), readKey, withRawInput)
import Term.KeyBar (layoutBar, renderBar)
import Term.Size (TermSize (..), getTermSize, withResizeCounter)
import Typst (typstPNG, typstPNGPages, typstPlain)
import UnliftIO.Temporary (withSystemTempFile)

-- | Run the app in the terminal. Every prompt clears the screen; a select
-- pages its message to fit the window and shows its options as large buttons
-- below it, rendered by typst (a key bar if typst fails).
runTermDialog
  ∷ ∀ es
   . IOE es
  → (∀ t. Reflex.Reflex t ⇒ App es t)
  → Eff es ()
runTermDialog io = \app → effIO io do
  prompts ← newTChanIO
  -- TODO: Get rid of this unsafeUnEff
  race_ (supervisePrompts prompts) $ Internal.unsafeUnEff $ runReflexHeadless \r →
    let MkReflexAction act = runWidget' (runApp io prompts app)
     in runEffReader r act

-- | Run queued prompts on a dedicated thread, off the reflex host thread, so a
-- blocking prompt never stalls the reflex runtime. Prompts are run in the order
-- they are enqueued; since each question only resolves once the previous one is
-- answered, they never overlap.
supervisePrompts ∷ TChan (IO ()) → IO ()
supervisePrompts prompts = forever (join (atomically (readTChan prompts)))

-- | Interpret the dialog program into a 'Widget'.
runApp ∷ ∀ h t e. Handle (h t) ⇒ IOE e → TChan (IO ()) → App e t → Widget h t e ()
runApp io prompts = \app → runKleisliProgram interpret app ()
 where
  interpret ∷ Cmd e t i o → i → Widget h t e o
  interpret = \case
    Run f → \i' → MkWidget $ Left <$> f i'
    Query input → \prompt → MkWidget $ fmap Right $ hideOnFire $ MkReflexAction $ effReader $ \r → withReflex r do
      (ev, fire) ← reflex r newTriggerEvent
      initial ← reflex r $ sample (current prompt)
      updates ← effIO io newTChanIO
      -- Forward every later value of the prompt 'Dynamic' to the running session.
      _ ← performEffEvent r $ ffor (updated prompt) \p → effIO io $ atomically $ writeTChan updates p
      -- The widget body runs once, when this question becomes active, so we
      -- enqueue a single prompt session straight away. The session draws the
      -- prompt and, on every update, kills the in-flight prompt thread and
      -- redraws with the fresh value; 'fire' delivers the final answer back
      -- through the trigger queue once the supervisor thread has run it.
      effIO io $ atomically $ writeTChan prompts $ runPromptSession input updates fire initial
      pure ev

-- TODO: This can certainly be done more elegantly.

-- | Run a single question on the supervisor thread: draw the prompt and wait for
-- either an answer or a fresh value from the prompt 'Dynamic'. A fresh value kills
-- the in-flight prompt thread and redraws, so the terminal always reflects the
-- latest state.
runPromptSession
  ∷ Input opts res
  → TChan (Prompt opts)
  -- ^ Later values of the prompt 'Dynamic'.
  → (res → IO ())
  -- ^ Deliver the answer once the user responds.
  → Prompt opts
  -- ^ Initial prompt to draw.
  → IO ()
runPromptSession input updates fire = go
 where
  go prompt = do
    clearScreen >> setCursorPosition 0 0
    outcome ← withAsync (runPrompt input prompt) \running →
      atomically $
        (Left <$> waitSTM running)
          `orElse` (Right <$> (readTChan updates >>= drainTo))
    case outcome of
      Left answer → fire answer
      Right fresh → go fresh
  -- Coalesce a burst of updates so we only redraw for the most recent value.
  drainTo p = tryReadTChan updates >>= maybe (pure p) drainTo

-- | Render the prompt and collect an answer synchronously from the terminal.
runPrompt ∷ Input opts res → Prompt opts → IO res
runPrompt = \input (MkPrompt msg opts) →
  case input of
    InputSelect → selectInput msg opts
    InputSearch → searchInput msg opts
    InputText → let (initial, suggestions) = opts in textInput msg initial suggestions
    InputEditor → editorInput msg opts

-- | Render typst source to a PNG and show it inline via the kitty protocol. If
-- typst fails (e.g. a prompt referencing a missing/moving image), fall back to a
-- plain-text rendering via @pandoc@, and to the raw source if that fails too — a
-- prompt is never allowed to crash the session.
renderTypst ∷ Text → IO ()
renderTypst = \src →
  typstPNG src >>= \case
    Right img → showImage img >> putTextLn ""
    Left _ → typstPlain src >>= \fallback → putTextLn (fromMaybe src fallback)

-- | One screenful of the prompt message.
data Page
  = -- | A PNG sized to the message area.
    ImagePage ByteString
  | -- | Plain-text fallback lines, each at most as wide as the terminal.
    TextPage [Text]

-- | Height in pixels of the smallest typst message page that still shows a line of text inside its frame.
minPagePixels ∷ Int
minPagePixels = 100

-- | Height in pixels of one terminal row.
cellHeight ∷ TermSize → Int
cellHeight = \size → max 1 (size.pixelHeight `div` size.rows)

-- | Split the message into pages of @msgRows@ terminal rows, rendered by typst, falling back to plain text when typst
-- fails or the area is too short for the frame. A message that fits on one page gets a page only as high as it needs.
messagePages ∷ TermSize → Int → Text → IO [Page]
messagePages size msgRows msg
  | msgRows * cellHeight size < minPagePixels = textPages
  | otherwise =
      typstPNGPages (min 1080 size.pixelWidth) (msgRows * cellHeight size) (cellHeight size) msg
        >>= either (const textPages) (pure . fmap ImagePage)
 where
  textPages = do
    plain ← fromMaybe msg <$> typstPlain msg
    let wrapped = concatMap (\l → if Text.null l then [l] else Text.chunksOf size.cols l) (Text.lines plain)
        pages = TextPage <$> chunksOfList msgRows wrapped
    pure (if null pages then [TextPage []] else pages)
  chunksOfList n xs = case splitAt n xs of
    (h, []) → [h | not (null h)]
    (h, t) → h : chunksOfList n t

-- | What a select shows below its message pages.
data Footer
  = -- | The options rendered by typst, and the terminal rows the image takes.
    FooterImage ByteString Int
  | -- | The options as the ANSI key bar, used when typst fails.
    FooterBar

-- | Typst source for the options strip, @columns@ of LCARS buttons each showing its key and label.
optionsSource ∷ Int → [(Text, Text)] → Text
optionsSource width entries =
  "#set page(width: "
    <> show width
    <> " * px, margin: (left: pad + arm + gap, rest: pad), background: options-frame)\n"
    <> "#dialog-options("
    <> show columns
    <> ", ("
    <> foldMap entry entries
    <> "))\n"
 where
  columns = max 1 (width `div` 260)
  entry (k, l) = "(\"" <> typstString k <> "\", \"" <> typstString (Text.unwords (Text.words l)) <> "\"),"

-- | Small closed set: show the message in pages that fit the terminal and the options as large typst-rendered
-- buttons below it (a key bar if typst fails); Space/PageDown/PageUp flip pages and an option key answers.
selectInput ∷ Text → Seq (Text, a) → IO a
selectInput = \msg opts → withRawInput $ withResizeCounter \resizes → do
  let keyed = assignKeys (toList opts)
      entries = [(one (toUpper k), label) | (k, (label, _)) ← keyed]
      widest = navLabel 999 999
      navLabel (page ∷ Int) (total ∷ Int) = "Seite " <> show page <> "/" <> show total
      navEntry page total = ("␣", Text.justifyLeft (Text.length widest) ' ' (navLabel page total))
      layout = do
        seen ← readTVarIO resizes
        size ← getTermSize
        let width = min 1080 size.pixelWidth
            minMsgRows = (minPagePixels + cellHeight size - 1) `div` cellHeight size
            barRows = length (renderBar (layoutBar size.cols (entries <> [navEntry 999 999])))
        footer ←
          typstPNG (optionsSource width entries) <&> \case
            Right png
              | Just h ← pngHeight png
              , let rows = (h + cellHeight size - 1) `div` cellHeight size
              , size.rows - rows >= minMsgRows →
                  FooterImage png rows
            _ → FooterBar
        let reserved = case footer of
              FooterImage _ rows → rows
              FooterBar → barRows
            msgRows = max 1 (size.rows - reserved)
        pages ←
          if size.rows - reserved < 1
            then pure [TextPage []]
            else messagePages size msgRows msg
        pure (seen, size, footer, pages)
      draw size footer pages page = do
        clearScreen
        setCursorPosition 0 0
        case pages !!? page of
          Just (ImagePage png) → placeImage png
          Just (TextPage ls) → traverse_ putTextLn ls
          Nothing → pass
        let below = case pages of
              [ImagePage png] → (\h → (h + cellHeight size - 1) `div` cellHeight size) <$> pngHeight png
              [TextPage ls] → Just (length ls)
              _ → Nothing
        case footer of
          FooterImage png rows → setCursorPosition (fromMaybe (max 0 (size.rows - rows)) below) 0 >> placeImage png
          FooterBar → do
            let n = length pages
                bar = renderBar (layoutBar size.cols (entries <> [navEntry (page + 1) n | n > 1]))
            forM_ (zip [fromMaybe (max 0 (size.rows - length bar)) below ..] (take size.rows bar)) \(r, line) →
              setCursorPosition r 0 >> putText line
        hFlush stdout
      loop st@(seen, size, footer, pages) page = do
        draw size footer pages page
        race (atomically (readTVar resizes >>= check . (/= seen))) readKey >>= \case
          Left () → layout >>= \l@(_, _, _, pages') → loop l (min page (length pages' - 1))
          Right key → case key of
            KeyEof → fail "selectInput: Aborted by user"
            KeyPageDown → loop st (min (length pages - 1) (page + 1))
            KeyChar ' ' → loop st (min (length pages - 1) (page + 1))
            KeyPageUp → loop st (max 0 (page - 1))
            KeyChar c
              | Just (_, (_, x)) ← find ((== toLower c) . toLower . fst) keyed →
                  x <$ (setCursorPosition (max 0 (size.rows - 1)) 0 >> putTextLn "")
            _ → loop st page
  layout >>= \l → loop l 0

-- | Assign each option a single-key hint, preferring an (alphanumeric) character
-- taken from its own label so hints are mnemonic (e.g. @[y] Yes@, @[n] No@).
-- Collisions and label-less options fall back to the generic 'keyHints' pool.
assignKeys ∷ [(Text, a)] → [(Char, (Text, a))]
assignKeys = go []
 where
  go _ [] = []
  go used (opt@(label, _) : rest) =
    let candidates = preferred label <> keyHints
        key = fromMaybe '?' (find (`notElem` used) candidates)
     in (key, opt) : go (key : used) rest
  preferred = filter isAlphaNum . toString . Text.toLower

-- | Fallback key hints handed out when a label yields no free character.
keyHints ∷ [Char]
keyHints = ['1' .. '9'] <> ['a' .. 'z'] <> ['A' .. 'Z']

-- | Large closed set: pipe the labels through @fzf@ and map the choice back to
-- its value. A cancel or unrecognised selection just re-launches @fzf@, since the
-- prompt has to yield an answer. @--height@ keeps fzf off the alternate screen so
-- the prompt image rendered above it stays visible.
searchInput ∷ Text → Seq (Text, a) → IO a
searchInput = \msg opts → do
  renderTypst msg
  let table = Map.fromList (toList opts)
      candidates = Text.unlines (fst <$> toList opts)
      -- The message is already shown in the typst image above, so fzf only needs a bare prompt.
      pc =
        setStdin (byteStringInput (LBS.fromStrict (encodeUtf8 candidates))) $
          proc "fzf" ["--height=~80%", "--layout=reverse", "--prompt", "> "]
      go = do
        (code, out) ← readProcessStdout pc
        case code of
          ExitSuccess → do
            let selected = Text.dropWhileEnd (\c → c == '\n' || c == '\r') (decodeUtf8 (LBS.toStrict out))
            maybe go pure (Map.lookup selected table)
          ExitFailure _ → liftIO $ fail "searchInput: Aborted by user"
  go

-- | Free text: prefill the initial value and offer the suggestions as Tab
-- completions (not shown in the prompt image). Ctrl-D on an empty line cancels.
textInput ∷ Text → Text → Seq Text → IO (Maybe Text)
textInput = \msg initial suggestions → do
  renderTypst msg
  let completion = completeWord Nothing "" $ \partial →
        pure
          [ simpleCompletion sug
          | sug ← toString <$> toList suggestions
          , partial `isPrefixOf` sug
          ]
      settings = setComplete completion defaultSettings
  res ← runInputT settings $ getInputLineWithInitial "> " (toString initial, "")
  pure (toText <$> res)

-- | Multiline input: open @$VISUAL@/@$EDITOR@ on a temp file seeded with the
-- initial contents. A terminal editor takes over the alternate screen, so the
-- typst image can't be shown alongside it; instead the message is written as a
-- comment-style header above a separator and stripped back out of the result.
editorInput ∷ Text → Text → IO Text
editorInput = \msg initial → do
  mVisual ← lookupEnv "VISUAL"
  mEditor ← lookupEnv "EDITOR"
  -- Show the prompt as readable prose in the buffer header, not raw typst markup.
  plain ← fromMaybe msg <$> typstPlain msg
  let editorCmd = fromMaybe "vi" (mVisual <|> mEditor)
      header =
        Text.unlines $
          [marker <> " " <> l | l ← Text.lines plain]
            <> [marker <> " " <> Text.replicate 60 "-"]
      contents = header <> "\n" <> initial
  withSystemTempFile "dialog.txt" $ \path handle → do
    BS.hPutStr handle (encodeUtf8 contents)
    hClose handle
    runProcess_ (proc editorCmd [path])
    stripHeader . decodeUtf8 <$> readFileBS path
 where
  marker = "#"
  -- Drop the leading comment block (message + separator) and the blank line
  -- after it; any '#' the user writes in the body below is preserved.
  stripHeader =
    Text.intercalate "\n"
      . dropWhile Text.null
      . dropWhile (marker `Text.isPrefixOf`)
      . Text.lines
