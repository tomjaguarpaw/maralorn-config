module Bluefin.Reflex
  ( Reflex
  , reflex
  , reflexIO
  , MonadReflex
  , MonadReflexIO
  , performEffEvent
  , withReflex
  , ReflexAction (..)
  , runWithReplaceEff
  , dynEffEv
  , dynEff
  , dynToEv
  , liftEff
  )
where

import Bluefin.Compound
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex.Internal
import Control.Monad.Fix (MonadFix)
import Reflex hiding (Reflex)
import Reflex qualified
import Relude hiding (Handle, State)

liftEff ∷ Eff e a → ReflexAction h t e a
liftEff = \act → MkReflexAction $ effReader $ const $ useImpl act

runWithReplaceEff
  ∷ e :> es
  ⇒ Reflex h t root e
  → ReflexAction h t root r
  → Event t (ReflexAction h t root b)
  → Eff es (r, Event t b)
runWithReplaceEff = \ReflexHandle{runWithReplaceImpl} initial ev → useImpl (runWithReplaceImpl initial ev)

dynEff ∷ e :> es ⇒ Reflex h t root e → Dynamic t (ReflexAction h t root a) → Eff es (Event t a)
dynEff = \r dyn' → do
  in_ev ← dynToEv r dyn'
  snd <$> runWithReplaceEff r pass in_ev

dynToEv ∷ e :> es ⇒ Reflex h t root e → Dynamic t a → Eff es (Event t a)
dynToEv = \r dyn' → reflex r $ do
  pb ← getPostBuild
  pure $ leftmost [updated dyn', current dyn' <@ pb]

dynEffEv ∷ e :> es ⇒ Reflex h t root e → Dynamic t (ReflexAction h t root (Event t b)) → Eff es (Event t b)
dynEffEv = \r dyn' → do
  ev ← dynEff r dyn'
  reflex r $ switchHold never ev

withReflex ∷ Reflex h t root es → (Reflex.Reflex t ⇒ a) → a
withReflex = \ReflexHandle{spiderData = MkSpiderData{}} x → x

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

performEffEvent ∷ er :> es ⇒ Reflex s t root er → Event t (Eff root a) → Eff es (Event t a)
performEffEvent = \r@ReflexHandle{runInRoot, spiderData = MkSpiderData{io}} ev →
  reflexIO io r $ performEvent $ liftIO . runInRoot . const <$> ev

reflex
  ∷ ∀ a t root e es r
   . e :> es
  ⇒ Reflex a t root e
  → (∀ m. MonadReflex t m ⇒ m r)
  → Eff es r
reflex r a = reflexRunSpiderData r.spiderData a

reflexIO
  ∷ (er :> es, eio :> es)
  ⇒ IOE eio
  → Reflex a t root er
  → (∀ m. MonadReflexIO t m ⇒ m r)
  → Eff es r
reflexIO _ r a = reflexRunSpiderData r.spiderData a
