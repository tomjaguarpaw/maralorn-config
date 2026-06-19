{- | A small, backend-agnostic DSL for asking the user a sequence of questions.

You describe a dialog as a 'Dialog' \/ 'App' arrow that threads each answer into
the next question and, finally, into whatever you want to do with the results.
The same description can then be run by different backends:

* "Bluefin.Dialog.Term" — 'Bluefin.Dialog.Term.runTermDialog' renders prompts as
  inline terminal images (typst → PNG) and collects answers with single-key
  selects, @fzf@, @haskeline@ and @$EDITOR@.
* "Bluefin.Dialog.ReflexDom" — renders the same dialog in the browser.

== A complete example

Enable @-XArrows@ and write the dialog with @proc@ notation. Each question is the
arrow 'query' fed a 'Prompt'; the smart constructors below ('select', 'search',
'freeText', 'editor') build the prompts, and 'effect' \/ 'effectIO' splice in
plain effects.

@
{\-\# LANGUAGE Arrows \#-\}
import "Bluefin.Dialog"
import Bluefin.Dialog.Term (runTermDialog)
import "Bluefin.Eff"
import "Bluefin.IO"
import qualified Reflex

data Paradigm = Functional | Imperative deriving stock Show

app ∷ Reflex.'Reflex.Reflex' t ⇒ 'Bluefin.IO.IOE' e → 'App' e t
app io = proc () → do
  paradigm ← 'query' ⤙ 'select' "Pick a *paradigm*"
                        [("Functional", Functional), ("Imperative", Imperative)]
  name     ← 'query' ⤙ 'freeText' "What is your *name*?" "Alonzo" ["Ada", "Grace"]
  'effectIO' io putTextLn ⤙ "Hi " <> name <> ", you picked " <> show paradigm

main ∷ IO ()
main = 'runEff' \\io → 'runTermDialog' io (app io)
@

Because a 'Dialog' is an ordinary 'Control.Arrow.Arrow' you can also build it
point-free with @('>>>')@, branch with 'Control.Arrow.ArrowChoice', etc.
-}
module Bluefin.Dialog
  ( -- * Programs
    Dialog
  , App

    -- * Asking questions
  , query
  , queryDyn

    -- ** Building prompts
  , Prompt (..)
  , Input (..)
  , select
  , search
  , freeText
  , editor

    -- * Running effects
  , effect
  , effectEff
  , effectIO

    -- * Instruction set
    -- $instructions
  , Cmd (..)

    -- * Aborting
  , UserAbort (..)
  )
where

import Bluefin.Compound (Handle)
import Bluefin.Dialog.Definition
import Bluefin.Eff (Eff)
import Bluefin.IO (IOE, effIO)
import Bluefin.Reflex (ReflexAction, liftEff)
import Control.Arrow (arr)
import Control.Arrow.Operational (op)
import Data.Sequence qualified as Seq
import Reflex (Dynamic, Reflex, constDyn)
import Relude hiding (Handle)

{- $instructions

The raw 'Cmd' constructors are re-exported for backend authors and for the
rare program that needs to construct instructions by hand. Everyday dialogs
only need the combinators above.
-}

{- | Ask the user a (static) question and return their answer.

This is the workhorse arrow. Feed it a 'Prompt' — most easily built with
'select', 'search', 'freeText' or 'editor' — and bind the result:

@
answer ← 'query' ⤙ 'select' "Coffee or tea?" [("Coffee", False), ("Tea", True)]
@

The prompt is fixed for the lifetime of the question. Use 'queryDyn' if you need
the prompt to react to earlier answers.
-}
query ∷ Reflex t ⇒ Dialog e t (Prompt a) a
query = arr constDyn >>> queryDyn

{- | Like 'query', but the prompt is a reflex 'Dynamic' so it can change while
the question is on screen (e.g. to reflect an earlier answer). The question still
resolves to a single @a@ once the user commits.
-}
queryDyn ∷ Dialog e t (Dynamic t (Prompt a)) a
queryDyn = op Query

{- | A small closed set of options shown all at once, each selectable with a
single key. Pairs are @(label, value)@; the label is shown, the value returned.

@
'query' ⤙ 'select' "= Pick a color" [("Red", '#'FF0000), ("Green", '#'00FF00)]
@
-}
select ∷ Text → [(Text, a)] → Prompt a
select msg opts = MkPrompt{msg, input = InputSelect (Seq.fromList opts)}

{- | A large closed set of options, filtered interactively (e.g. with @fzf@).
Pairs are @(label, value)@, exactly as for 'select'; use this instead of
'select' when there are too many options to scan by eye.
-}
search ∷ Text → [(Text, a)] → Prompt a
search msg opts = MkPrompt{msg, input = InputSearch (Seq.fromList opts)}

{- | A free-text field. The second argument prefills the field; the third offers
static completion suggestions (e.g. on @\<Tab\>@). The user may accept, complete
or type something else entirely.

@
'query' ⤙ 'freeText' "Your *name*?" "Alonzo" ["Ada", "Grace", "Curry"]
@
-}
freeText ∷ Text → Text → [Text] → Prompt Text
freeText msg initial suggestions =
  MkPrompt{msg, input = InputText initial (Seq.fromList suggestions)}

{- | A multiline editor (e.g. @$EDITOR@) seeded with the given initial contents.
Returns whatever the user saves. Handy for commit messages and other long-form
input.
-}
editor ∷ Text → Text → Prompt Text
editor msg initial = MkPrompt{msg, input = InputEditor initial}

{- | Splice an arbitrary reflex effect into the dialog, turning its input into
its output. This is the most general effect combinator; 'effectEff' and
'effectIO' are usually more convenient.

The supplied function must work for /any/ handle @h@, mirroring 'Cmd'\'s 'Run'.
-}
effect ∷ (∀ h. Handle (h t) ⇒ i → ReflexAction h t e o) → Dialog e t i o
effect f = op (Run f)

{- | Splice a plain bluefin 'Eff' action into the dialog.

@
'effectEff' (\\msg → effIO io (putTextLn msg)) ⤙ summary
@
-}
effectEff ∷ (i → Eff e o) → Dialog e t i o
effectEff f = effect (liftEff . f)

{- | Splice a plain 'IO' action into the dialog, given an 'IOE' handle.

The most common way to act on collected answers — print a summary, write a file,
… :

@
'effectIO' io putTextLn ⤙ "You answered: " <> answer
@
-}
effectIO ∷ IOE e → (i → IO o) → Dialog e t i o
effectIO io f = effectEff (effIO io . f)
