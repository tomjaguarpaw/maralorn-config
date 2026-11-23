{-# LANGUAGE Arrows #-}

-- | A small, backend-agnostic DSL for asking the user a sequence of questions.
--
-- You describe a dialog as a 'Dialog' \/ 'App' arrow that threads each answer into
-- the next question and, finally, into whatever you want to do with the results.
-- The same description can then be run by different backends:
--
-- * "Bluefin.Dialog.Term" — 'Bluefin.Dialog.Term.runTermDialog' renders prompts as
--   inline terminal images (typst → PNG) and collects answers with single-key
--   selects, @fzf@, @haskeline@ and @$EDITOR@.
-- * "Bluefin.Dialog.ReflexDom" — renders the same dialog in the browser.
-- * "Bluefin.Dialog.Html" — serves the dialog as plain HTML pages that any browser
--   answers with forms, or shows in its own window via @dialog-window@.
--
-- == A complete example
--
-- Enable @-XArrows@ and write the dialog with @proc@ notation. Each question is a
-- 'select' \/ 'search' \/ 'text' \/ 'editor' arrow fed a
-- 'Prompt', and 'effect' \/ 'effectIO' splice in plain effects.
--
-- @
-- {\-\# LANGUAGE Arrows \#-\}
-- import "Bluefin.Dialog"
-- import Bluefin.Dialog.Term (runTermDialog)
-- import "Bluefin.Eff"
-- import "Bluefin.IO"
-- import qualified Data.Sequence as Seq
-- import qualified Reflex
--
-- data Paradigm = Functional | Imperative deriving stock Show
--
-- app ∷ Reflex.'Reflex.Reflex' t ⇒ 'Bluefin.IO.IOE' e → 'App' e t
-- app io = proc () → do
--   paradigm ← 'select' ⤙ MkPrompt{msg = "Pick a *paradigm*", opts = Seq.fromList [("Functional", Functional), ("Imperative", Imperative)]}
--   name     ← 'text' ⤙ MkPrompt{msg = "What is your *name*?", opts = ("Alonzo", Seq.fromList ["Ada", "Grace"])}
--   'effectIO' io putTextLn ⤙ "Hi " <> fromMaybe "stranger" name <> ", you picked " <> show paradigm
--
-- main ∷ IO ()
-- main = 'runEff' \\io → 'runTermDialog' io (app io)
-- @
--
-- Because a 'Dialog' is an ordinary 'Control.Arrow.Arrow' you can also build it
-- point-free with @('>>>')@, branch with 'Control.Arrow.ArrowChoice', etc.
module Bluefin.Dialog
  ( -- * Programs
    Dialog
  , App
  , Visible (..)

    -- * Asking questions
  , Prompt (..)
  , select
  , search
  , text
  , editor
  , validatedText
  -- Dynamic prompts
  , selectDyn
  , searchDyn
  , textDyn

    -- * Typst markup
  , typstEscape
  , typstLines
  , typstString

    -- * Running effects
  , effect
  , effectEff
  , effectIO
  , effectIOAsync
  , Loader (..)
  , effectIOLoader
  , sampleDyn

    -- * Loops
  , untilLeftState
  , untilLeft
  , untilJust
  , loopAgain
  , loopExit

    -- * Instruction set
    -- $instructions
  , Cmd (..)
  )
where

import Bluefin.Compound (Handle)
import Bluefin.Dialog.Definition
import Bluefin.Eff (Eff)
import Bluefin.IO (IOE, effIO, effReader)
import Bluefin.Reflex (ReflexAction (MkReflexAction), liftEff, reflex, withReflex)
import Control.Arrow (returnA)
import Control.Arrow.Loop
import Control.Arrow.Operational (op)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (modifyMVar_)
import Data.Profunctor (lmap)
import Data.Text qualified as Text
import Reflex (Dynamic, Reflex, constDyn, current, foldDyn, holdDyn, newTriggerEvent, sample)
import Relude hiding (Handle)
import Typst (typstEscape, typstLines, typstString)

-- $instructions
--
-- The raw 'Cmd' constructors are re-exported for backend authors and for the
-- rare program that needs to construct instructions by hand. Everyday dialogs
-- only need the combinators above.

-- | Ask the question described by the 'Prompt' and return the answer. The 'Input'
-- tag fixes both the widget shown and the type of the prompt's 'opts'; the
-- 'select' family are the ready-made specialisations.
query ∷ Reflex t ⇒ Input opts res → Dialog e t (Prompt opts) res
query input = lmap constDyn (queryDyn input)

queryDyn ∷ Reflex t ⇒ Input opts res → Dialog e t (Dynamic t (Prompt opts)) res
queryDyn input = op (Query input)

-- | Ask the user to pick one value from a small set of @(label, value)@ options.
select ∷ Reflex t ⇒ Dialog e t (Prompt (Seq (Text, a))) a
select = query InputSelect

selectDyn ∷ Reflex t ⇒ Dialog e t (Dynamic t (Prompt (Seq (Text, a)))) a
selectDyn = queryDyn InputSelect

-- | Ask the user to pick one value from a large set of @(label, value)@ options,
-- filtered interactively.
search ∷ Reflex t ⇒ Dialog e t (Prompt (Seq (Text, a))) a
search = query InputSearch

searchDyn ∷ Reflex t ⇒ Dialog e t (Dynamic t (Prompt (Seq (Text, a)))) a
searchDyn = queryDyn InputSearch

-- | Ask the user for a line of text. The 'opts' are an initial value and a set of
-- completion suggestions. 'Nothing' when the user cancels.
text ∷ Reflex t ⇒ Dialog e t (Prompt (Text, Seq Text)) (Maybe Text)
text = query InputText

textDyn ∷ Reflex t ⇒ Dialog e t (Dynamic t (Prompt (Text, Seq Text))) (Maybe Text)
textDyn = queryDyn InputText

-- | Ask the user for multiline text, seeded with the 'opts' as initial contents.
editor ∷ Reflex t ⇒ Dialog e t (Prompt Text) Text
editor = query InputEditor

-- | Ask for a line of text until it validates. After a rejection the error is shown under
-- the question and the rejected input is pre-filled. 'Nothing' when the user cancels.
validatedText ∷ Reflex t ⇒ Dialog e t (Text, Text → Either Text a, Text) (Maybe a)
validatedText = proc (question, validate, prefill) → untilLeftState step ⤙ ((question, validate), ("", prefill))
 where
  step = proc ((question, validate), (err, prefill)) → do
    answer ← text ⤙ MkPrompt{msg = withError question err, opts = (prefill, mempty)}
    returnA
      ⤙ case answer of
        Nothing → Left Nothing
        Just raw → either (\newErr → Right (newErr, raw)) (Left . Just) (validate raw)
  withError question err
    | Text.null err = question
    | otherwise = question <> "\n\n" <> typstLines err

-- editorDyn is currently not implemented because the editor widget is not dynamic in the terminal backend.

-- | Splice an arbitrary reflex effect into the dialog. The most general effect
-- combinator; 'effectEff' and 'effectIO' are usually more convenient. The supplied
-- function must work for /any/ handle @h@.
effect ∷ (∀ h. Handle (h t) ⇒ i → ReflexAction h t e o) → Dialog e t i o
effect f = op (Run f)

-- | Splice a plain bluefin 'Eff' action into the dialog.
effectEff ∷ (i → Eff e o) → Dialog e t i o
effectEff f = effect (liftEff . f)

-- | Splice a plain 'IO' action into the dialog, given an 'IOE' handle.
effectIO ∷ IOE e → (i → IO o) → Dialog e t i o
effectIO io f = effectEff (effIO io . f)

-- | Start a plain 'IO' action in the background when the arrow runs, given an 'IOE' handle:
-- 'Nothing' until it has finished, then its result. Feed it to a @*Dyn@ prompt to fill the
-- question in once the data arrives. If the action throws, the exception goes to stderr and the
-- result stays 'Nothing', so catch what it may fail with.
effectIOAsync ∷ IOE e → (i → IO o) → Dialog e t i (Dynamic t (Maybe o))
effectIOAsync io f = effect \i' → MkReflexAction $ effReader \r → withReflex r do
  (finished, deliver) ← reflex r newTriggerEvent
  result ← reflex r (holdDyn Nothing (Just <$> finished))
  _ ← effIO io (forkIO (f i' >>= deliver))
  pure result

-- | Data loaded in the background whenever 'reload' is called, for @*Dyn@ prompts that keep
-- showing the last result while the next load runs.
data Loader t i o = MkLoader
  { latest ∷ Dynamic t (Maybe o)
  -- ^ 'Nothing' until a load has finished, then the results of the finished loads combined in
  --   the order they were started; an older load finishing after a newer one is dropped.
  , reload ∷ i → IO (STM o)
  -- ^ Start a load in the background; the transaction waits for this load's own result, before
  --   it is combined with the one held. If the load throws, the exception goes to stderr,
  --   'latest' keeps its value and the transaction never finishes, so catch what it may fail with.
  }

-- | Build a 'Loader' once, at the start of the app, and call its 'reload' from effects. The
-- function combines a newly loaded result with the one held, e.g. to keep the last good part
-- when a load fails; pass 'const' to replace it.
effectIOLoader ∷ IOE e → (o → o → o) → (i → IO o) → Dialog e t () (Loader t i o)
effectIOLoader io combine f = effect \() → MkReflexAction $ effReader \r → withReflex r do
  (finished, deliver) ← reflex r newTriggerEvent
  latest ← reflex r (foldDyn (\new old → Just (maybe new (combine new) old)) Nothing finished)
  (started, delivered) ← effIO io ((,) <$> newIORef (0 ∷ Int) <*> newMVar 0)
  pure
    MkLoader
      { latest
      , reload = \i' → do
          n ← atomicModifyIORef' started (\k → (k + 1, k + 1))
          result ← newEmptyTMVarIO
          void $ forkIO do
            o ← f i'
            modifyMVar_ delivered \d → if n > d then deliver o $> n else pure d
            atomically (putTMVar result o)
          pure (readTMVar result)
      }

-- | Sample a reflex 'Dynamic' to its current value when the arrow runs.
sampleDyn ∷ Dialog e t (Dynamic t a) a
sampleDyn = effect \dyn → MkReflexAction $ effReader \r → withReflex r $ reflex r (sample (current dyn))
