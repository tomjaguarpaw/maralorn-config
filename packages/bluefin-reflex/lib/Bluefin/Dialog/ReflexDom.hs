module Bluefin.Dialog.ReflexDom (runDomDialog) where

import Bluefin.Compound (makeOp, mapHandle, useImplUnder)
import Bluefin.Dialog
import Bluefin.Dialog.ReflexDom.TH (createCss)
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex
import Bluefin.Reflex.Dom
import Bluefin.Reflex.Widget (Widget (..), hideOnFire)
import Control.Arrow.Operational (runKleisliProgram)
import Data.Map.Strict qualified as Map
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Language.Haskell.TH (bindCode)
import Language.Haskell.TH.Syntax (liftTyped)
import Optics
import Reflex hiding (Reflex)
import Reflex qualified
import Reflex.Dom.Core hiding (Reflex, Widget, el, elAttr, (.~))
import Relude
import Typst (typstSVG)

runApp ∷ ∀ t e. IOE e → App e t → Widget Dom t e ()
runApp io = \app → runKleisliProgram interpret app ()
 where
  interpret ∷ Cmd e t i o → i → Widget Dom t e o
  interpret = \case
    Run f → \i' → MkWidget $ Left <$> f i'
    Query → \msg → MkWidget $ fmap Right $ hideOnFire $ MkReflexAction $ effReader $ \r → do
      img ← effIO io $ typstSVG "Hello World!"
      dom r do
        _ ← elDynHtmlAttr' "div" (Map.singleton "style" "") (pure img)
        input_element ← inputElement def
        let val = _inputElement_value input_element
        -- let raw = select (_element_events $ _inputElement_element $ input_element) SubmitTag
        ev ← domButton "Ok"
        pure $ current undefined <@ ev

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

runDomDialog
  ∷ IOE es
  → ( ∀ ei
       . ei <: es
      ⇒ BFWidget es ()
      → BFWidget es ()
      → IOE ei
      → Eff es ()
    )
  → (∀ t. Reflex.Reflex t ⇒ App es t)
  → Eff es ()
runDomDialog = \io engine app →
  engine
    (\r → runDomDialogHead r)
    (\r → runDomDialogBody r io app)
    io

runDomDialogHead
  ∷ ∀ er es t
   . (Reflex.Reflex t, er :> es)
  ⇒ Reflex Dom t er
  → Eff es ()
runDomDialogHead = \r → do
  el r "style" $ \r' →
    dom r' $ text [i|html, body { background: \#eff1f5; padding: 0; margin: 0; height: 100%; }\n#{css}|]
  elAttr r "link" (fromList [("rel", "manifest"), ("href", "/app.webmanifest")]) $ const pass

css ∷ Text
css = $$(bindCode createCss liftTyped)

runDomDialogBody
  ∷ ∀ t e es er
   . (Reflex.Reflex t, e <: es, er <: es)
  ⇒ Reflex Dom t er
  → IOE e
  → App e t
  → Eff es ()
runDomDialogBody = \r io app → do
  let MkWidget (MkReflexAction body) = runApp io app
  makeOp $ useImplUnder $ runEffReader (mapHandle r) (void body)

domInput ∷ (DomBuilder t m, MonadReflex t m) ⇒ Text → Text → m (Event t Text)
domInput = \prompt default' → mdo
  active ← holdDyn False eShow
  ev' ←
    dyn $
      active
        <&> \case
          False → domButton prompt <&> (\x → (x $> True, never))
          _ → do
            input' ←
              _inputElement_value
                <$> inputElement
                  ( def
                      & lensVL inputElementConfig_initialValue .~ default'
                      & lensVL inputElementConfig_elementConfig
                        % lensVL elementConfig_initialAttributes
                        %~ (<> "class" =: Text.unwords (buttonClss <> ["focus:bg-purple-100"]))
                  )
            ev ← domButton "OK"
            ev_hide ← domButton "X"
            pure (False <$ leftmost [ev_hide, ev], current input' <@ ev)
  eShow ← switchHold never (fst <$> ev')
  eSend ← switchHold never (snd <$> ev')
  pure eSend
