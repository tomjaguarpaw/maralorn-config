module Bluefin.Dialog (App, Cmd (..), Prompt (..), Input (..)) where

import Bluefin.Compound
import Bluefin.Reflex
import Control.Arrow.Operational
import Reflex hiding (Reflex)
import Relude hiding (Handle)

data Cmd e t i o where
  Run ∷ (∀ h. Handle (h t) ⇒ i → ReflexAction h t e o) → Cmd e t i o
  Query ∷ Cmd e t (Dynamic t (Prompt a)) a

type App e t = Program (Cmd e t) () ()

data Prompt a = MkPrompt
  { msg ∷ Text -- Will be rendered with typst
  , input ∷ Input a
  }

data Input a where
  InputSelect ∷ Seq (Text, a) → Input a -- Small closed set; backend auto-assigns key hints
  InputSearch ∷ Seq (Text, a) → Input a -- Large closed set; interactive filter
  InputText ∷ Text → Seq Text → Input Text -- Free text: initial value, static suggestions
  InputEditor ∷ Text → Input Text -- Multiline editor: initial contents
