{- | The core vocabulary of the dialog DSL.

This module only defines the data types — the 'Cmd' instruction set, the 'Prompt'
\/ 'Input' description of a single question and the 'Dialog' \/ 'App' program
aliases. The ergonomic surface (smart constructors and arrow combinators) lives
in "Bluefin.Dialog", which re-exports everything from here. Import this module
directly only when you need to pattern-match on the raw instructions — e.g. when
writing a new backend alongside "Bluefin.Dialog.Term" or
"Bluefin.Dialog.ReflexDom".
-}
module Bluefin.Dialog.Definition
  ( -- * Programs
    Dialog
  , App

    -- * Instructions
  , Cmd (..)

    -- * Prompts
  , Prompt (..)
  , Input (..)

    -- * Aborting
  , UserAbort (..)
  )
where

import Bluefin.Compound
import Bluefin.Reflex
import Control.Arrow.Operational
import Reflex hiding (Reflex)
import Relude hiding (Handle)

{- | The instruction set a 'Dialog' program is built from.

A dialog is an operational 'Program' over these two commands, so a backend
(see "Bluefin.Dialog.Term") interprets a dialog simply by giving meaning to each
constructor.
-}
data Cmd e t i o where
  {- | Run an arbitrary reflex effect, turning the input @i@ into an output @o@.
  Used for side effects that are not questions (printing a summary, writing a
  file, …). See 'Bluefin.Dialog.effect' and friends for convenient wrappers.
  -}
  Run ∷ (∀ h. Handle (h t) ⇒ i → ReflexAction h t e o) → Cmd e t i o
  {- | Ask the user the question described by the (possibly time-varying)
  'Prompt' and return their answer. See 'Bluefin.Dialog.query'.
  -}
  Query ∷ Cmd e t (Dynamic t (Prompt a)) a

{- | A dialog program: an arrow from @i@ to @o@ that may ask the user questions
('Query') and run effects ('Run') along the way.

@Dialog@ is an 'Control.Arrow.Arrow' (and 'Control.Arrow.ArrowChoice'), so it is
most naturally written with @-XArrows@ @proc@ notation. @e@ is the ambient
bluefin effect row and @t@ the reflex timeline; both are usually left polymorphic
and pinned down by the backend that runs the program.
-}
type Dialog e t = Program (Cmd e t)

{- | A self-contained dialog: takes no input and produces no result, just runs
for its questions and effects. This is what the backends
('Bluefin.Dialog.Term.runTermDialog', …) consume.
-}
type App e t = Dialog e t () ()

{- | A single question put to the user: a typst 'msg' rendered above the
'input' widget that collects the answer.
-}
data Prompt a = MkPrompt
  { msg ∷ Text
  {- ^ The prompt text. Rendered with <https://typst.app typst>, so it may
  contain headings, math, tables, lists, … (see "Typst").
  -}
  , input ∷ Input a
  -- ^ How the answer is collected.
  }

{- | How a 'Prompt' collects its answer. The constructor picks both the widget
shown to the user and the type @a@ of the result.

Prefer the smart constructors in "Bluefin.Dialog" ('Bluefin.Dialog.select',
'Bluefin.Dialog.search', 'Bluefin.Dialog.freeText', 'Bluefin.Dialog.editor')
over these constructors directly.
-}
data Input a where
  {- | Small closed set: each option is a @(label, value)@ pair. The backend
  shows them all at once and auto-assigns single-key hints.
  -}
  InputSelect ∷ Seq (Text, a) → Input a
  {- | Large closed set: each option is a @(label, value)@ pair, filtered
  interactively (e.g. via @fzf@).
  -}
  InputSearch ∷ Seq (Text, a) → Input a
  -- | Free text: an initial value plus static completion suggestions.
  InputText ∷ Text → Seq Text → Input Text
  -- | Multiline editor (e.g. @$EDITOR@) seeded with the given initial contents.
  InputEditor ∷ Text → Input Text

{- | Thrown when the user aborts a 'Query' instead of answering it (e.g. by
hitting @Ctrl-D@ at a select \/ text prompt, cancelling @fzf@, or exiting the
editor non-zero).

A backend that supports aborting (see "Bluefin.Dialog.Term") is handed a
@'Bluefin.Capability.Throw.Throw' UserAbort@ capability and raises this to
unwind the whole dialog. The caller installing that capability — with
'Bluefin.Capability.Throw.try', 'Bluefin.Capability.Throw.catch' or
'Bluefin.Capability.Throw.handle' — decides what an abort means.
-}
data UserAbort = UserAbort
  deriving stock Show
