module Bluefin.Reflex
  ( Build
  , build
  , buildIO
  , MonadReflex
  , MonadReflexIO
  , performEffEvent
  , BuildAction
  , RunWithReplaceImpl
  , buildAction
  , runWithReplaceEff
  , dynEffEv
  , dynEff
  , dynToEv
  , liftEff
  )
where

import Bluefin.Compound
import Bluefin.DslBuilderEff (dslBuilderEff)
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex.Internal
import Control.Monad.Fix (MonadFix)
import Reflex
import Relude hiding (Handle, State)

liftEff ∷ Eff e a → BuildAction h t e a
liftEff = \act → dslBuilderEff \_ → useImpl act

buildAction ∷ (∀ ei. Reflex t ⇒ Build h t root ei → Eff (ei :& root) a) → BuildAction h t root a
buildAction = \f → dslBuilderEff \r@MkBuild{spiderData = MkSpiderData{}} → f r

runWithReplaceEff
  ∷ ∀ h t root e es r b
   . (e :> es, root :> es, Handle (h t))
  ⇒ RunWithReplaceImpl h t
  → Build h t root e
  → BuildAction h t root r
  → Event t (BuildAction h t root b)
  → Eff es (r, Event t b)
runWithReplaceEff = \runWithReplaceImpl r@MkBuild{ioRoot} initial ev →
  withEffToIO_ ioRoot \runInEs →
    runInEs $
      useImpl $
        runWithReplaceImpl
          r
          (\act → runInEs $ useImpl $ act ioRoot)
          initial
          ev

dynEff
  ∷ (e :> es, root :> es, Handle (h t))
  ⇒ RunWithReplaceImpl h t → Build h t root e → Dynamic t (BuildAction h t root a) → Eff es (Event t a)
dynEff = \runWithReplaceImpl r dyn' → do
  in_ev ← dynToEv r dyn'
  snd <$> runWithReplaceEff runWithReplaceImpl r pass in_ev

dynToEv ∷ e :> es ⇒ Build h t root e → Dynamic t a → Eff es (Event t a)
dynToEv = \r dyn' → build r $ do
  pb ← getPostBuild
  pure $ leftmost [updated dyn', current dyn' <@ pb]

dynEffEv
  ∷ (e :> es, root :> es, Handle (h t))
  ⇒ RunWithReplaceImpl h t → Build h t root e → Dynamic t (BuildAction h t root (Event t b)) → Eff es (Event t b)
dynEffEv = \runWithReplaceImpl r dyn' → do
  ev ← dynEff runWithReplaceImpl r dyn'
  build r $ switchHold never ev

-- Uncommented: Other available type classes which I don’t want to expose.
type MonadReflexIO t m =
  ( Adjustable t m
  , -- , MonadCatch m
    MonadFix (Performable m)
  , MonadFix m
  , -- MonadHold t (Performable m)
    MonadHold t m
  , -- , MonadIO (HostFrame t)
    MonadIO (Performable m)
  , MonadIO m
  , -- MonadMask m
    -- , MonadRef (HostFrame t)
    --  MonadSample t (Performable m)
    MonadSample t m
  , TriggerEvent t m
  , -- , MonadThrow m
    NotReady t m
  , PerformEvent t m
  , PostBuild t m
  -- , PrimMonad (HostFrame t)
  -- Causes issues: , Ref (HostFrame t) ~ IORef
  -- , Ref m ~ IORef
  -- , ReflexHost t
  )

type MonadReflex t m =
  ( Adjustable t m
  , MonadFix m
  , MonadHold t m
  , MonadSample t m
  , TriggerEvent t m
  , NotReady t m
  , PerformEvent t m
  , PostBuild t m
  )

performEffEvent ∷ (er :> es, root :> es) ⇒ Build s t root er → Event t (Eff root a) → Eff es (Event t a)
performEffEvent = \MkBuild{ioRoot, spiderData} ev →
  withEffToIO_ ioRoot \runInIO →
    runInIO $
      reflexRunSpiderData spiderData $
        performEvent $
          liftIO . runInIO . useImpl <$> ev

build
  ∷ ∀ a t root e es r
   . e :> es
  ⇒ Build a t root e
  → (∀ m. MonadReflex t m ⇒ m r)
  → Eff es r
build r a = reflexRunSpiderData r.spiderData a

buildIO
  ∷ (er :> es, eio :> es)
  ⇒ IOE eio
  → Build a t root er
  → (∀ m. MonadReflexIO t m ⇒ m r)
  → Eff es r
buildIO _ r a = reflexRunSpiderData r.spiderData a
