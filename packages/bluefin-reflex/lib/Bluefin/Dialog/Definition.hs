-- | The core vocabulary of the dialog DSL.
--
-- This module only defines the data types — the 'Cmd' instruction set, the 'Prompt'
-- \/ 'Input' description of a single question and the 'Dialog' \/ 'App' program
-- aliases. The ergonomic surface (smart constructors and arrow combinators) lives
-- in "Bluefin.Dialog", which re-exports everything from here. Import this module
-- directly only when you need to pattern-match on the raw instructions — e.g. when
-- writing a new backend alongside "Bluefin.Dialog.Term" or
-- "Bluefin.Dialog.ReflexDom" or "Bluefin.Dialog.Html".
module Bluefin.Dialog.Definition
  ( -- * Programs
    Dialog
  , App
  , Visible (..)

    -- * Instructions
  , Cmd (..)

    -- * Prompts
  , Prompt (..)
  , Input (..)
  )
where

import Bluefin.Compound
import Bluefin.Reflex
import Control.Arrow.Operational
import Reflex (Dynamic)
import Relude hiding (Handle)

-- | The instruction set a 'Dialog' program is built from.
--
-- A dialog is an operational 'Program' over these two commands, so a backend
-- (see "Bluefin.Dialog.Term") interprets a dialog simply by giving meaning to each
-- constructor.
data Cmd e t i o where
  -- | Run an arbitrary reflex effect, turning the input @i@ into an output @o@.
  --   Used for side effects that are not questions (printing a summary, writing a
  --   file, …). See 'Bluefin.Dialog.effect' and friends for convenient wrappers.
  Run ∷ (∀ h. Handle (h t) ⇒ i → ReflexAction h t e o) → Cmd e t i o
  -- | Ask the user the question described by the 'Prompt' and return their
  --   answer. See 'Bluefin.Dialog.query'.
  Query ∷ Input opts res → Cmd e t (Dynamic t (Prompt opts)) res

-- | A dialog program: an arrow from @i@ to @o@ that may ask the user questions
-- ('Query') and run effects ('Run') along the way.
--
-- @Dialog@ is an 'Control.Arrow.Arrow' (and 'Control.Arrow.ArrowChoice'), so it is
-- most naturally written with @-XArrows@ @proc@ notation. @e@ is the ambient
-- bluefin effect row and @t@ the reflex timeline; both are usually left polymorphic
-- and pinned down by the backend that runs the program.
type Dialog e t = Program (Cmd e t)

-- | A self-contained dialog: takes no input and produces no result, just runs
-- for its questions and effects. This is what the backends
-- ('Bluefin.Dialog.Term.runTermDialog', …) consume.
type App e t = Dialog e t () ()

-- | Whether a page shows the dialog now.
data Visible = Visible | Hidden
  deriving stock (Eq, Show)

-- | A single question put to the user: a typst 'msg' rendered above the widget
-- that collects the answer.
data Prompt opts = MkPrompt
  { msg ∷ Text
  -- ^ The prompt text. Rendered with <https://typst.app typst>, so it may
  --   contain headings, math, tables, lists, … (see "Typst").
  , opts ∷ opts
  -- ^ The data the widget is built from (options, initial value, …). Its type is
  --   fixed by the 'Input' tag in the 'Query' command.
  }
  deriving stock Functor

-- | The kind of widget a 'Query' shows and, with it, the type of the prompt's
-- 'opts' and of the result. The 'Bluefin.Dialog.select' family pairs each tag
-- with 'Bluefin.Dialog.query' for everyday use.
data Input opts res where
  -- | Small closed set: each option is a @(label, value)@ pair. The label is
  --   plain text, shown as is; unlike the prompt's 'msg' it is not typst
  --   markup. The backend shows them all at once and auto-assigns single-key
  --   hints.
  InputSelect ∷ Input (Seq (Text, a)) a
  -- | Large closed set: each option is a plain-text @(label, value)@ pair as
  --   for 'InputSelect', filtered interactively (e.g. via @fzf@).
  InputSearch ∷ Input (Seq (Text, a)) a
  -- | Free text: an initial value plus static completion suggestions. 'Nothing' when
  --   the user cancels instead of answering.
  InputText ∷ Input (Text, Seq Text) (Maybe Text)
  -- | Multiline editor (e.g. @$EDITOR@) seeded with the given initial contents.
  InputEditor ∷ Input Text Text
