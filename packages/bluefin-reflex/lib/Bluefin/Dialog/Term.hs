module Bluefin.Dialog.Term (runTermDialog) where

import Bluefin.Compound (Handle)
import Bluefin.Dialog
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex (ReflexAction (MkReflexAction), liftEff)
import Bluefin.Reflex.Headless (runReflexHeadless)
import Control.Arrow.Operational (runKleisliProgram)
import Reflex
import Relude hiding (Handle)
import Term.Image (showImage)
import Typst (typstPNG)

runTermDialog
  ∷ ∀ es
   . IOE es
  → (∀ t. Reflex.Reflex t ⇒ App es t)
  → Eff es ()
runTermDialog io = \app →
  runReflexHeadless \r → runEffReader r $ do
    let MkReflexAction act = runKleisliProgram interpret app ()
    never <$ act
 where
  interpret ∷ Handle (h t) ⇒ Cmd es t i o → i → ReflexAction h t es o
  interpret = \case
    Effect f → f
    Prompt → \msg → do
      liftEff $ effIO io $ do
        img ← typstPNG "Hello World!"
        showImage img
        getLine
