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
  { msg ∷ Text
  , input ∷ Input a
  }

data Input a where
  InputText ∷ (Text → Either a (Seq (Text, a))) → Input a -- Input a line, only accept one of the offered values
  InputEditText ∷ Text → Input Text -- A multiline text editor
  InputSelect ∷ Seq (Text, a) → Input a -- Select one of the options
