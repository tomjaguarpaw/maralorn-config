{-# OPTIONS_GHC -Wno-orphans #-}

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

import Bluefin.Capability.Modify (Modify, get, put)
import Bluefin.Compound
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex.Internal
import Control.Concurrent (Chan)
import Control.Monad (ap)
import Control.Monad.Fix (MonadFix)
import Data.Dependent.Sum (DSum)
import GHC.Base qualified as GHC
import Reflex hiding (Reflex, runRequesterT)
import Reflex qualified
import Reflex.Requester.Base.Internal (RequesterState)
import Reflex.Spider.Internal (HasSpiderTimeline, SpiderHostFrame, runSpiderHostFrame, unEventM)
import Relude hiding (Handle, State, get, put)

liftEff ∷ Eff e a → ReflexAction h t e a
liftEff = \act → MkReflexAction $ effReader $ const $ useImpl act

runWithReplaceEff
  ∷ e :> es
  ⇒ Reflex h t e
  → ReflexAction h t es r
  → (Event t (ReflexAction h t es b))
  → Eff es (r, Event t b)
runWithReplaceEff = \ReflexHandle{runWithReplaceImpl} → useImplIn <$> runWithReplaceImpl

dynEff ∷ e :> es ⇒ Reflex h t e → Dynamic t (ReflexAction h t es a) → Eff es (Event t a)
dynEff = \r dyn' → do
  in_ev ← dynToEv r dyn'
  snd <$> runWithReplaceEff r pass in_ev

dynToEv ∷ e :> es ⇒ Reflex h t e → Dynamic t a → Eff es (Event t a)
dynToEv = \r dyn' → reflex r $ do
  pb ← getPostBuild
  pure $ leftmost [updated dyn', current dyn' <@ pb]

dynEffEv ∷ e :> es ⇒ Reflex h t e → Dynamic t (ReflexAction h t es (Event t b)) → Eff es (Event t b)
dynEffEv = \r dyn' → do
  ev ← dynEff r dyn'
  reflex r $ switchHold never ev

withReflex ∷ Reflex h t es → (Reflex.Reflex t ⇒ a) → a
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

performEffEvent ∷ er :> es ⇒ Reflex s t er → Event t (Eff es a) → Eff es (Event t a)
performEffEvent = \r ev → do
  let MkSpiderData{io} = r.spiderData
  withEffToIO_ io \runInIO →
    runInIO $ reflexRunSpiderData r.spiderData $ performEvent (liftIO . runInIO <$> ev)

reflex
  ∷ ∀ a t e es r
   . e :> es
  ⇒ Reflex a t e
  → (∀ m. MonadReflex t m ⇒ m r)
  → Eff es r
reflex r a = reflexRunSpiderData r.spiderData a

reflexIO
  ∷ (er :> es, eio :> es)
  ⇒ IOE eio
  → Reflex a t er
  → (∀ m. MonadReflexIO t m ⇒ m r)
  → Eff es r
reflexIO _ r a = reflexRunSpiderData r.spiderData a
