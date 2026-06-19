{-# LANGUAGE Arrows #-}

{- | A small example program for 'runTermDialog'.

It walks through every 'Input' constructor in turn — a single-key select, an
@fzf@-backed search, a free-text field with completions and a @$EDITOR@ based
multiline editor — and renders each prompt message with a non-trivial chunk of
typst (headings, math, tables, lists) so the terminal image backend gets a
proper workout.

Run it from this directory with something like:

> cabal repl --with-ghc=... # or however you load the package, then :main

It needs the @typst@ and @fzf@ binaries on @$PATH@ and an image-capable
terminal (kitty/iTerm-style inline images).
-}
module Main where

import Bluefin.Compound (Handle)
import Bluefin.Dialog
import Bluefin.Dialog.Term (runTermDialog)
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex (ReflexAction, liftEff)
import Control.Arrow hiding (app)
import Control.Arrow.Operational (Program, op)
import Control.Category
import Data.Sequence qualified as Seq
import Reflex qualified
import Relude hiding (Handle, id, (.))

data Paradigm = Functional | Imperative | Logic | ArrayOriented
  deriving stock Show

-- | The example dialog: ask four questions, then echo a summary.
app ∷ ∀ t e. Reflex.Reflex t ⇒ IOE e → App e t
app io = proc () → do
  paradigm ← query ⤙ paradigmPrompt
  package ← query ⤙ packagePrompt
  name ← query ⤙ namePrompt
  commit ← query ⤙ commitPrompt
  let report ∷ Text
      report =
        unlines
          [ "You picked the " <> show paradigm <> " paradigm and reach for \"" <> package <> "\" first."
          , "I'll call you " <> name <> "."
          , ""
          , "Your commit message was:"
          , commit
          ]
  effect (liftEff . effIO io . putTextLn) ⤙ report

-- | Issue a 'Query' for a constant prompt.
query ∷ Reflex.Reflex t ⇒ Program (Cmd e t) (Prompt a) a
query = arr Reflex.constDyn >>> op Query

-- | Run a plain effect as part of the program.
effect ∷ (∀ h. Handle (h t) ⇒ inp → ReflexAction h t e o) → Program (Cmd e t) inp o
effect f = op (Run f)

-- | Small closed set → single-key select. Note the table and inline math.
paradigmPrompt ∷ Prompt Paradigm
paradigmPrompt =
  MkPrompt
    { msg =
        unlines
          [ "= Programming paradigm"
          , ""
          , "Pick the *style* that matches your taste — a pure function is just a mapping"
          , ""
          , "$ f : A -> B $"
          , ""
          , "while everything else mutates state along the way."
          , ""
          , "#table("
          , "  columns: 2,"
          , "  [*Paradigm*], [*Mantra*],"
          , "  [Functional], [_no side effects_],"
          , "  [Imperative], [_step by step_],"
          , "  [Logic], [_declare the goal_],"
          , "  [Array], [_think in bulk_],"
          , ")"
          ]
    , input =
        InputSelect $
          Seq.fromList
            [ ("Functional", Functional)
            , ("Imperative", Imperative)
            , ("Logic", Logic)
            , ("Array-oriented", ArrayOriented)
            ]
    }

-- | Large closed set → @fzf@ search.
packagePrompt ∷ Prompt Text
packagePrompt =
  MkPrompt
    { msg =
        unlines
          [ "= Hackage package"
          , ""
          , "Which library do you reach for *first*? Start typing to #emph[fuzzy-match]"
          , "against the list below."
          ]
    , input =
        InputSearch $
          Seq.fromList $
            map (\x → (x, x)) $
              [ "aeson"
              , "relude"
              , "optics"
              , "reflex"
              , "bluefin"
              , "containers"
              , "text"
              , "lens"
              , "servant"
              , "megaparsec"
              , "string-interpolate"
              , "typed-process"
              ]
    }

-- | Free text with an initial value and static completion suggestions.
namePrompt ∷ Prompt Text
namePrompt =
  MkPrompt
    { msg =
        unlines
          [ "Hello! What should I *call* you?"
          , ""
          , "Accept the prefilled handle, hit #raw(\"<Tab>\") for a suggestion, or just"
          , "type your own."
          ]
    , input = InputText "Alonzo" (Seq.fromList ["Ada", "Grace", "Haskell", "Curry"])
    }

-- | Multiline editor seeded with a template.
commitPrompt ∷ Prompt Text
commitPrompt =
  MkPrompt
    { msg =
        unlines
          [ "= Commit message"
          , ""
          , "Write something a future reader will thank you for:"
          , ""
          , "+ a concise summary line"
          , "+ a blank line"
          , "+ then the _why_, not the _what_"
          ]
    , input =
        InputEditor $
          unlines
            [ "Summarise the change here"
            , ""
            , "Explain the reasoning below."
            ]
    }

main ∷ IO ()
main = runEff \io → runTermDialog io (app io)
