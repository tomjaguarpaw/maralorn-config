module Bluefin.Dialog.ReflexDom (runDomDialog) where

import Bluefin.Compound (makeOp, mapHandle, useImplUnder)
import Bluefin.Dialog hiding (text)
import Bluefin.Dialog.Definition (Input (..))
import Bluefin.Dialog.ReflexDom.TH (createCss)
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex
import Bluefin.Reflex.Dom
import Bluefin.Reflex.Internal (runAction)
import Bluefin.Reflex.Widget (Widget (..), hideOnFire)
import Control.Arrow.Operational (runKleisliProgram)
import Control.Concurrent.Async (concurrently)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import Language.Haskell.TH (bindCode)
import Language.Haskell.TH.Syntax (liftTyped)
import Optics
import Reflex
import Reflex.Dom.Core hiding (Widget, el, elAttr, (.~))
import Reflex.Dom.Core qualified as Dom
import Relude
import Typst (typstPlain, typstSVG)

-- | Interpret the dialog program into a 'Widget'. 'Run' yields its result
-- immediately (@Left@); 'Query' renders the question via 'renderQuery' (@Right@),
-- and 'hideOnFire' removes the whole prompt once the user commits an answer. The
-- 'Widget' monad then replaces it with the continuation.
runApp ∷ ∀ t e. IOE e → App e t → Widget Dom t e ()
runApp io = \app → runKleisliProgram interpret app ()
 where
  interpret ∷ Cmd e t i o → i → Widget Dom t e o
  interpret = \case
    Run f → \i' → MkWidget $ \_ → Left <$> f i'
    Query input → \prompt → MkWidget $ \runWithReplaceImpl → fmap Right $ hideOnFire runWithReplaceImpl $ renderQuery runWithReplaceImpl io input prompt

-- | Render a question that tracks the prompt 'Dynamic': on every update the
-- inner widget is torn down and rebuilt from the fresh 'Prompt' (via 'dynEffEv'),
-- and the answer event follows the current build.
renderQuery
  ∷ ∀ e es t opts res
   . e :> es
  ⇒ RunWithReplaceImpl Dom t → IOE e → Input opts res → Dynamic t (Prompt opts) → BuildAction Dom t es (Event t res)
renderQuery runWithReplaceImpl io = \input prompt → buildAction \r →
  dynEffEv @Dom @t @es runWithReplaceImpl r $ ffor prompt (renderPrompt io input)

-- | Render one snapshot of the prompt: the typst 'msg' as SVG above the input
-- widget that collects the answer. The typst source is recompiled on every rebuild.
renderPrompt ∷ e :> es ⇒ IOE e → Input opts res → Prompt opts → BuildAction Dom t es (Event t res)
renderPrompt io = \input MkPrompt{msg, opts} → buildAction \r → do
  rendered ← effIO io $ concurrently (typstSVG 480 msg) (typstSVG 1000 msg)
  case rendered of
    (Right narrow, Right wide) → dom r $ do
      Dom.elClass "div" "[&_svg]:block [&_svg]:w-full [&_svg]:h-auto" do
        _ ← elDynHtmlAttr' "div" ("class" =: "md:hidden") (constDyn narrow)
        _ ← elDynHtmlAttr' "div" ("class" =: "max-md:hidden") (constDyn wide)
        pass
      renderInput input opts
    -- typst failed: show a readable plain-text fallback instead of crashing.
    _ → do
      plain ← effIO io $ fromMaybe msg <$> typstPlain msg
      dom r $ do
        Dom.elClass "pre" "p-2 max-lg:text-xs" $ Dom.text plain
        renderInput input opts

-- | Map each 'Input' constructor to the browser widget that collects its answer.
renderInput ∷ (MonadWidget t m, MonadReflex t m) ⇒ Input opts res → opts → m (Event t res)
renderInput = \input opts →
  case input of
    InputSelect → selectWidget opts
    InputSearch → searchWidget opts
    InputText → let (initial, suggestions) = opts in textWidget initial suggestions
    InputEditor → editorWidget opts

-- | Small closed set: one button per option, the value fires on click. Mirrors
-- the Term backend's single-key select, but in the browser we just offer buttons.
selectWidget ∷ DomBuilder t m ⇒ Seq (Text, a) → m (Event t a)
selectWidget = \opts → do
  evs ← forM (toList opts) $ \(label, val) → do
    ev ← domButton label
    pure (val <$ ev)
  pure (leftmost evs)

-- | Large closed set: a text field filters the options by case-insensitive
-- substring (the browser analogue of the Term backend's @fzf@); the matches are
-- shown as clickable buttons, and pressing Enter selects the top match.
searchWidget ∷ (MonadWidget t m, MonadReflex t m) ⇒ Seq (Text, a) → m (Event t a)
searchWidget = \opts → do
  inp ←
    inputElement
      ( def
          & lensVL inputElementConfig_elementConfig
            % lensVL elementConfig_initialAttributes
            %~ (<> ("class" =: Text.unwords (buttonClss <> ["focus:bg-purple-100"]) <> "autofocus" =: ""))
      )
  let searchText = _inputElement_value inp
      matches q (label, _) = Text.toLower q `Text.isInfixOf` Text.toLower label
      hits = ffor searchText $ \q → filter (matches q) (toList opts)
  evClick ←
    (switchHold never =<<) $ dyn $ ffor hits $ \rows →
      fmap leftmost $ forM rows $ \(label, val) → do
        ev ← domButton label
        pure (val <$ ev)
  let enterEv = keypress Enter (_inputElement_element inp)
      enterSel = fmapMaybe (fmap snd . viaNonEmpty head) (current hits <@ enterEv)
  pure (leftmost [evClick, enterSel])

-- | Free text: an input prefilled with the initial value, offering the
-- suggestions as a @\<datalist\>@. The current value fires on OK or Enter;
-- 'Nothing' fires on Zurück or Escape.
textWidget ∷ MonadWidget t m ⇒ Text → Seq Text → m (Event t (Maybe Text))
textWidget = \initial suggestions → do
  Dom.elAttr "datalist" ("id" =: suggestionListId) $
    forM_ (toList suggestions) $
      \s → Dom.elAttr "option" ("value" =: s) pass
  inp ←
    inputElement
      ( def
          & lensVL inputElementConfig_initialValue .~ initial
          & lensVL inputElementConfig_elementConfig
            % lensVL elementConfig_initialAttributes
            %~ (<> ("class" =: Text.unwords (buttonClss <> ["focus:bg-purple-100"]) <> "list" =: suggestionListId <> "autofocus" =: ""))
      )
  ok ← domButton "OK"
  back ← domButton "Zurück"
  let val = _inputElement_value inp
      enterEv = keypress Enter (_inputElement_element inp)
      escEv = keydown Escape (_inputElement_element inp)
  pure $
    leftmost
      [ Just <$> (current val <@ leftmost [ok, enterEv])
      , Nothing <$ leftmost [back, escEv]
      ]

-- | A fixed id for the free-text suggestion list. Only one prompt is on screen
-- at a time, so a single shared id is enough.
suggestionListId ∷ Text
suggestionListId = "dialog-suggestions"

-- | Multiline input: a textarea prefilled with the initial contents. The current
-- value fires on OK (Enter is left to insert newlines).
editorWidget ∷ MonadWidget t m ⇒ Text → m (Event t Text)
editorWidget = \initial → do
  ta ←
    textAreaElement
      ( def
          & lensVL textAreaElementConfig_initialValue .~ initial
          & lensVL textAreaElementConfig_elementConfig
            % lensVL elementConfig_initialAttributes
            %~ ( <>
                   "class"
                     =: Text.unwords ["font-mono", "border", "w-full", "h-[70vh]", "p-2", "m-1", "max-lg:text-xs", "focus:bg-purple-100"]
               )
      )
  ok ← domButton "OK"
  pure (current (_textAreaElement_value ta) <@ ok)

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
  → (∀ t. Reflex t ⇒ App es t)
  → Eff es ()
runDomDialog = \io engine app →
  engine
    (\runWithReplaceImpl r → runDomDialogHead runWithReplaceImpl r)
    (\runWithReplaceImpl r → runDomDialogBody runWithReplaceImpl r io app)
    io

runDomDialogHead
  ∷ ∀ er es t
   . (Reflex t, er :> es)
  ⇒ RunWithReplaceImpl Dom t
  → Build Dom t er
  → Eff es ()
runDomDialogHead = \_ r → do
  el r "style" $ \_ r' →
    dom r' $ text [i|html, body { background: \#eff1f5; padding: 0; margin: 0; height: 100%; }\n#{css}|]
  elAttr r "link" (fromList [("rel", "manifest"), ("href", "/app.webmanifest")]) $ \_ _ → pass
  elAttr r "base" (fromList [("target", "_blank")]) $ \_ _ → pass
  elAttr r "meta" (fromList [("name", "viewport"), ("content", "width=device-width, initial-scale=1")]) $ \_ _ → pass

css ∷ Text
css = $$(bindCode createCss liftTyped)

runDomDialogBody
  ∷ ∀ t e es er
   . (Reflex t, e <: es, er <: es)
  ⇒ RunWithReplaceImpl Dom t
  → Build Dom t er
  → IOE e
  → App e t
  → Eff es ()
runDomDialogBody = \runWithReplaceImpl r io app → do
  let MkWidget action = runApp io app
  makeOp $ useImplUnder $ void (runAction (action runWithReplaceImpl) (mapHandle r))
