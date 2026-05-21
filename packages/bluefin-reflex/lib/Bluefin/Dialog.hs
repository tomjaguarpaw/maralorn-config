module Bluefin.Dialog (runApp, App, Cmd (..)) where

import Bluefin.Compound
import Bluefin.Eff
import Bluefin.IO (effReader)
import Bluefin.Reflex
import Bluefin.Reflex.Dom
import Control.Arrow.Operational
import Data.Text qualified as Text
import Reflex hiding (Reflex)
import Reflex.Dom.Core hiding (Element, Reflex, Widget)
import Relude hiding (Handle)

data Cmd e t i o where
  Effect ∷ (∀ h. Handle (h t) ⇒ i → ReflexAction h t e o) → Cmd e t i o
  Prompt ∷ Cmd e t (Dynamic t Text) Text

type App e t = Program (Cmd e t) () ()

runApp ∷ ∀ t e. App e t → Widget Dom t e ()
runApp = \app → runKleisliProgram interpret app ()
 where
  interpret ∷ Cmd e t i o → i → Widget Dom t e o
  interpret = \case
    Effect f → \i → Widget $ do
      res ← f i
      ReflexAction $ effReader $ \r → reflex r $ (res <$) <$> getPostBuild
    Prompt → \msg → Widget $ ReflexAction $ effReader $ \r → dom r do
      dynText msg
      input_element ← inputElement def
      let val = _inputElement_value input_element
      --let raw = select (_element_events $ _inputElement_element $ input_element) SubmitTag
      ev ← domButton "Ok"
      pure $ current val <@ ev

domButton ∷ DomBuilder t m ⇒ Text → m (Event t ())
domButton = \label → do
  (e, _) ←
    elAttr'
      "button"
      ( "type" =: "button"
          <> "class" =: Text.unwords (buttonClss <> ["active:bg-purple-100"])
      )
      $ text label
  pure $ domEvent Click e

buttonClss ∷ [Text]
buttonClss =
  [ "lg:p-0.5"
  , "lg:px-2"
  , "p-3"
  , "px-5"
  , "m-1"
  , "bg-blue-100"
  ]

-- Prompt → \dyn → do
--   el "label" $ dynText dyn

-- OLD

data Element t a where
  TextElement ∷ Text → Element t ()
  ButtonElement ∷ Text → Element t (Event t ())
  PromptElement ∷ Text → Text → Element t (Event t Text)
  BreakElement ∷ Element t ()

render ∷ e :> es ⇒ Reflex Dialog t e → Element t a → Eff es a
render = (.payload) >>> \(DialogHandle run) → useImpl . run

newtype Dialog t e = DialogHandle (∀ a. Element t a → Eff e a)

-- text ∷ e :> es ⇒ Reflex Dialog t e → Text → Eff es ()
-- text = \r lbl → render r (TextElement lbl)

newline ∷ e :> es ⇒ Reflex Dialog t e → Eff es ()
newline = \r → render r (BreakElement)

input ∷ e :> es ⇒ Reflex Dialog t e → Text → Text → Eff es (Event t Text)
input = \r lbl default' → render r (PromptElement lbl default')

button ∷ e :> es ⇒ Reflex Dialog t e → Text → Eff es (Event t ())
button = \r lbl → render r (ButtonElement lbl)
