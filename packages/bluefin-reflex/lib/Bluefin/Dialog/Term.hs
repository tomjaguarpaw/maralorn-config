module Bluefin.Dialog.Term (runTermDialog) where

import Bluefin.Capability.Throw (Throw, throw)
import Bluefin.Compound (Handle)
import Bluefin.Dialog
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex (ReflexAction (MkReflexAction), dynEff, liftEff, withReflex)
import Bluefin.Reflex.Headless (runReflexHeadless)
import Bluefin.Reflex.Widget (Widget (..), hideOnFire, runWidget')
import Control.Arrow.Operational (runKleisliProgram)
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
import System.Process.Typed (byteStringInput, proc, readProcessStdout, runProcess, setStdin)
import Term.Image (showImage)
import Typst (typstPNG)
import UnliftIO.Temporary (withSystemTempFile)

runTermDialog
  ∷ ∀ eb es
   . eb <: es
  ⇒ IOE es
  → Throw UserAbort eb
  {- ^ Raised when the user aborts a prompt instead of answering it (e.g. @Ctrl-D@
  at a select \/ text prompt, cancelling @fzf@, or exiting the editor non-zero).
  Install it with 'Bluefin.Capability.Throw.try', 'Bluefin.Capability.Throw.catch'
  or 'Bluefin.Capability.Throw.handle' to decide what an abort means.
  -}
  → Bool
  -- ^ Clear the screen before every prompt.
  → (∀ t. Reflex.Reflex t ⇒ App es t)
  → Eff es ()
runTermDialog io abort = \clear app →
  runReflexHeadless \r →
    let MkReflexAction act = runWidget' (runApp io abort clear app)
     in runEffReader r act

{- | Interpret the dialog program into a 'Widget'. 'Run' yields its result
immediately (@Left@); 'Query' is driven reactively (@Right@): 'dynToEv' turns
the prompt 'Dynamic' into an 'Event' (firing at post-build and on every update),
'performEffEvent' runs the blocking terminal IO when it fires, and 'hideOnFire'
tears the prompt down once an answer arrives. The 'Widget' monad then replaces
it with the continuation. If 'runPrompt' reports an abort (@Nothing@) the dialog
is unwound by throwing 'UserAbort' through the supplied 'Throw' capability.
-}
runApp ∷ ∀ h t eb es. (Handle (h t), eb <: es) ⇒ IOE es → Throw UserAbort eb → Bool → App es t → Widget h t es ()
runApp io abort clear = \app → runKleisliProgram interpret app ()
 where
  interpret ∷ Cmd es t i o → i → Widget h t es o
  interpret = \case
    Run f → \i' → MkWidget $ Left <$> f i'
    Query → \dynPrompt → MkWidget $ fmap Right $ hideOnFire $ MkReflexAction $ effReader $ \r → withReflex r do
      dynEff r $ ffor dynPrompt \MkPrompt{msg, input} → liftEff do
        answer ← effIO io $ do
          when clear (clearScreen >> setCursorPosition 0 0)
          runPrompt msg input
        maybe (throw abort UserAbort) pure answer

{- | Render the prompt and collect an answer synchronously from the terminal,
or @Nothing@ if the user aborts (@Ctrl-D@, an @fzf@ cancel, or a non-zero
editor exit).
-}
runPrompt ∷ Text → Input a → IO (Maybe a)
runPrompt = \msg input →
  case input of
    InputSelect opts → selectInput msg opts
    InputSearch opts → searchInput msg opts
    InputText initial suggestions → textInput msg initial suggestions
    InputEditor initial → editorInput msg initial

-- | Render typst source to a PNG and show it inline via the kitty protocol.
renderTypst ∷ Text → IO ()
renderTypst = \src → do
  img ← typstPNG src
  showImage img
  putTextLn ""

{- | Small closed set: render the options (with auto-assigned single-key hints)
into the prompt image and read one key. An unrecognised key is ignored;
@Ctrl-D@ \/ EOF aborts the query (@Nothing@).
-}
selectInput ∷ Text → Seq (Text, a) → IO (Maybe a)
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
      Nothing → pure Nothing
      Just c → case find ((== toLower c) . toLower . fst) keyed of
        Just (_, (_, x)) → pure (Just x)
        Nothing → go keyed

{- | Assign each option a single-key hint, preferring an (alphanumeric) character
taken from its own label so hints are mnemonic (e.g. @[y] Yes@, @[n] No@).
Collisions and label-less options fall back to the generic 'keyHints' pool.
-}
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

{- | Large closed set: pipe the labels through @fzf@ and map the choice back to
its value. An unrecognised selection re-launches @fzf@; cancelling @fzf@ (a
non-zero exit, e.g. @Esc@) aborts the query (@Nothing@). @--height@ keeps fzf
off the alternate screen so the prompt image rendered above it stays visible.
-}
searchInput ∷ Text → Seq (Text, a) → IO (Maybe a)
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
            maybe go (pure . Just) (Map.lookup selected table)
          ExitFailure _ → pure Nothing
  go

{- | Free text: prefill the initial value and offer the suggestions as Tab
completions (not shown in the prompt image). @Ctrl-D@ \/ EOF aborts the query
(@Nothing@).
-}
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
  pure $ fmap toText res

{- | Multiline input: open @$VISUAL@/@$EDITOR@ on a temp file seeded with the
initial contents. A terminal editor takes over the alternate screen, so the
typst image can't be shown alongside it; instead the message is written as a
comment-style header above a separator and stripped back out of the result.
Exiting the editor non-zero (e.g. @:cq@ in vim) aborts the query (@Nothing@).
-}
editorInput ∷ Text → Text → IO (Maybe Text)
editorInput = \msg initial → do
  mVisual ← lookupEnv "VISUAL"
  mEditor ← lookupEnv "EDITOR"
  let editorCmd = fromMaybe "vi" (mVisual <|> mEditor)
      header =
        Text.unlines $
          [marker <> " " <> l | l ← Text.lines msg]
            <> [marker <> " " <> Text.replicate 60 "-"]
      contents = header <> "\n" <> initial
  withSystemTempFile "dialog.txt" $ \path handle → do
    BS.hPutStr handle (encodeUtf8 contents)
    hClose handle
    runProcess (proc editorCmd [path]) >>= \case
      ExitFailure _ → pure Nothing
      ExitSuccess → Just . stripHeader . decodeUtf8 <$> readFileBS path
 where
  marker = "#"
  -- Drop the leading comment block (message + separator) and the blank line
  -- after it; any '#' the user writes in the body below is preserved.
  stripHeader =
    Text.intercalate "\n"
      . dropWhile Text.null
      . dropWhile (marker `Text.isPrefixOf`)
      . Text.lines
