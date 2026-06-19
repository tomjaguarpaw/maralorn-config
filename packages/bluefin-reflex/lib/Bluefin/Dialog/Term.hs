module Bluefin.Dialog.Term (runTermDialog) where

import Bluefin.Compound (Handle)
import Bluefin.Dialog
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex (ReflexAction (MkReflexAction), reflex)
import Bluefin.Reflex.Headless (runReflexHeadless)
import Control.Arrow.Operational (runKleisliProgram)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum, toLower)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Reflex
import Relude hiding (Handle)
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
import Typst (typstPNG)
import UnliftIO.Temporary (withSystemTempFile)

runTermDialog
  ∷ ∀ es
   . IOE es
  → (∀ t. Reflex.Reflex t ⇒ App es t)
  → Eff es ()
runTermDialog io = \app →
  runReflexHeadless \r → runEffReader r $ do
    let MkReflexAction act = runKleisliProgram interpret app ()
    never <$ act
 where
  interpret ∷ Handle (h t) ⇒ Cmd es t i o → i → ReflexAction h t es o
  interpret = \case
    Run f → f
    Query → \dynPrompt → MkReflexAction $ effReader $ \r → do
      MkPrompt{msg, input} ← reflex r $ sample $ current dynPrompt
      effIO io $ runPrompt msg input

-- | Render the prompt and collect an answer synchronously from the terminal.
runPrompt ∷ Text → Input a → IO a
runPrompt = \msg input → do
  renderMsg msg
  case input of
    InputSelect opts → selectInput opts
    InputSearch opts → searchInput msg opts
    InputText initial suggestions → textInput initial suggestions
    InputEditor initial → editorInput initial

-- | Show the (typst-rendered) prompt message as an inline image.
renderMsg ∷ Text → IO ()
renderMsg = \msg → do
  img ← typstPNG msg
  showImage img
  putTextLn ""

-- | Small closed set: list options with auto-assigned single-key hints and read one key.
selectInput ∷ Seq (Text, a) → IO a
selectInput = \opts → do
  let keyed = assignKeys (toList opts)
  for_ keyed $ \(k, (label, _)) →
    putTextLn $ "  [" <> one k <> "] " <> label
  runInputT defaultSettings (go keyed)
 where
  go keyed =
    getInputChar "> " >>= \case
      Nothing → liftIO $ fail "selectInput: end of input"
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

-- | Large closed set: pipe the labels through @fzf@ and map the choice back to
-- its value. A cancel or unrecognised selection just re-launches @fzf@, since the
-- prompt has to yield an answer.
searchInput ∷ Text → Seq (Text, a) → IO a
searchInput = \msg opts → do
  let table = Map.fromList (toList opts)
      candidates = Text.unlines (fst <$> toList opts)
      promptArg = Text.unwords (Text.words msg) <> "> "
      pc =
        setStdin (byteStringInput (LBS.fromStrict (encodeUtf8 candidates))) $
          proc "fzf" ["--prompt", toString promptArg]
      go = do
        (code, out) ← readProcessStdout pc
        case code of
          ExitSuccess → do
            let selected = Text.dropWhileEnd (\c → c == '\n' || c == '\r') (decodeUtf8 (LBS.toStrict out))
            maybe go pure (Map.lookup selected table)
          ExitFailure _ → go
  go

-- | Free text: prefill the initial value and offer the suggestions as completions.
textInput ∷ Text → Seq Text → IO Text
textInput = \initial suggestions → do
  let completion = completeWord Nothing "" $ \partial →
        pure
          [ simpleCompletion sug
          | sug ← toString <$> toList suggestions
          , partial `isPrefixOf` sug
          ]
      settings = setComplete completion defaultSettings
  res ← runInputT settings $ getInputLineWithInitial "> " (toString initial, "")
  pure $ maybe initial toText res

-- | Multiline input: open @$VISUAL@/@$EDITOR@ on a temp file seeded with the initial contents.
editorInput ∷ Text → IO Text
editorInput = \initial → do
  mVisual ← lookupEnv "VISUAL"
  mEditor ← lookupEnv "EDITOR"
  let editor = fromMaybe "vi" (mVisual <|> mEditor)
  withSystemTempFile "dialog.txt" $ \path handle → do
    BS.hPutStr handle (encodeUtf8 initial)
    hClose handle
    runProcess_ (proc editor [path])
    decodeUtf8 <$> readFileBS path
