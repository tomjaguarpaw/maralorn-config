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
import Control.Concurrent.Async (async, cancel, race_, waitSTM)
import Control.Concurrent.STM (TChan, newTChanIO, orElse, readTChan, tryReadTChan, writeTChan)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum, toLower)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Reflex
import Relude hiding (Handle)
import System.Console.ANSI (clearScreen, setCursorPosition)
import System.Console.Haskeline
  ( completeWord
  , defaultSettings
  , getInputChar
  , getInputLineWithInitial
  , runInputT
  , setComplete
  , simpleCompletion
  )
import System.Exit (ExitCode (..))
import System.IO (hClose)
import System.Process.Typed (byteStringInput, proc, readProcessStdout, runProcess_, setStdin)
import Term.Image (showImage)
import Typst (typstPNG, typstPlain)
import UnliftIO.Temporary (withSystemTempFile)

runTermDialog
  ∷ ∀ es
   . IOE es
  → Bool
  -- ^ Clear the screen before every prompt.
  → (∀ t. Reflex.Reflex t ⇒ App es t)
  → Eff es ()
runTermDialog io = \clear app → effIO io do
  prompts ← newTChanIO
  -- TODO: Get rid of this unsafeUnEff
  race_ (supervisePrompts prompts) $ Internal.unsafeUnEff $ runReflexHeadless \r →
    let MkReflexAction act = runWidget' (runApp io clear prompts app)
     in runEffReader r act

-- | Run queued prompts on a dedicated thread, off the reflex host thread, so a
-- blocking prompt never stalls the reflex runtime. Prompts are run in the order
-- they are enqueued; since each question only resolves once the previous one is
-- answered, they never overlap.
supervisePrompts ∷ TChan (IO ()) → IO ()
supervisePrompts prompts = forever (join (atomically (readTChan prompts)))

-- | Interpret the dialog program into a 'Widget'.
runApp ∷ ∀ h t e. Handle (h t) ⇒ IOE e → Bool → TChan (IO ()) → App e t → Widget h t e ()
runApp io clear prompts = \app → runKleisliProgram interpret app ()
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
      effIO io $ atomically $ writeTChan prompts $ runPromptSession clear input updates fire initial
      pure ev

-- TODO: This can certainly be done more elegantly.

-- | Run a single question on the supervisor thread: draw the prompt and wait for
-- either an answer or a fresh value from the prompt 'Dynamic'. A fresh value kills
-- the in-flight prompt thread and redraws, so the terminal always reflects the
-- latest state.
runPromptSession
  ∷ Bool
  -- ^ Clear the screen before every (re)draw.
  → Input opts res
  → TChan (Prompt opts)
  -- ^ Later values of the prompt 'Dynamic'.
  → (res → IO ())
  -- ^ Deliver the answer once the user responds.
  → Prompt opts
  -- ^ Initial prompt to draw.
  → IO ()
runPromptSession clear input updates fire = go
 where
  go prompt = do
    when clear (clearScreen >> setCursorPosition 0 0)
    running ← async (runPrompt input prompt)
    outcome ←
      atomically $
        (Left <$> waitSTM running)
          `orElse` (Right <$> (readTChan updates >>= drainTo))
    case outcome of
      Left answer → fire answer
      Right fresh → cancel running >> go fresh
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

-- | Small closed set: render the options (with auto-assigned single-key hints)
-- into the prompt image and read one key.
selectInput ∷ Text → Seq (Text, a) → IO a
selectInput = \msg opts → do
  let keyed = assignKeys (toList opts)
  renderTypst (msg <> optionsTypst keyed)
  runInputT defaultSettings (go keyed)
 where
  optionsTypst keyed =
    separatorTypst
      <> "#table(\n"
      <> "  columns: 2,\n"
      <> "  column-gutter: 1em,\n"
      <> "  row-gutter: 0.4em,\n"
      <> "  stroke: none,\n"
      <> "  align: (center + horizon, left + horizon),\n"
      <> Text.concat [row k label | (k, (label, _)) ← keyed]
      <> ")"
  -- Each hint key sits in a filled blue square badge; the label follows in the next column.
  row k label =
    "  [#box(width: 1.6em, height: 1.6em, fill: "
      <> ctpBlue
      <> ")[#align(center + horizon)[#strong(text(fill: white)["
      <> Text.toUpper (one k)
      <> "])]]], ["
      <> label
      <> "],\n"
  go keyed =
    getInputChar "> " >>= \case
      Nothing → liftIO $ fail "selectInput: Aborted by user"
      Just c → case find ((== toLower c) . toLower . fst) keyed of
        Just (_, (_, x)) → pure x
        Nothing → go keyed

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

-- | A horizontal rule, used to set the prompt message apart from the options below it.
separatorTypst ∷ Text
separatorTypst = "\n\n#line(length: 100%, stroke: 0.5pt + " <> ctpSurface2 <> ")\n\n"

-- Catppuccin Latte palette entries (matching the typst page background), as typst color values.
ctpBlue, ctpSurface2 ∷ Text
ctpBlue = "rgb(\"#1e66f5\")"
ctpSurface2 = "rgb(\"#acb0be\")"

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
