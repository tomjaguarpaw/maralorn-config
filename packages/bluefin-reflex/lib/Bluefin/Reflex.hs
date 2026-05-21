{-# LANGUAGE UnboxedTuples #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Bluefin.Reflex
  ( Reflex (..)
  , Widget (..)
  , SpiderData (..)
  , reflex
  , reflexIO
  , MonadReflex
  , MonadReflexIO
  , performEffEvent
  , runRequesterT
  , runPerformEventT
  , withReflex
  , reflexRunSpiderData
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
import Bluefin.Internal qualified as Internal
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

-- | Reflex Effect Handle
data Reflex a t (es ∷ Effects) where
  ReflexHandle
    ∷ { spiderData ∷ SpiderData t es
      , payload ∷ a t es
      , runWithReplaceImpl
          ∷ ∀ e r b
           . ReflexAction a t e r
          → (Event t (ReflexAction a t e b))
          → Eff (e :& es) (r, Event t b)
      }
    → Reflex a t es
  deriving Handle via OneWayCoercibleHandle (Reflex a t)

instance (Handle (a t), e <: es) ⇒ OneWayCoercible (Reflex a t e) (Reflex a t es) where
  oneWayCoercibleImpl = oneWayCoercibleTrustMe $ \ReflexHandle{spiderData, payload, runWithReplaceImpl} →
    ReflexHandle
      { spiderData = mapHandle spiderData
      , payload = mapHandle payload
      , runWithReplaceImpl = \initial ev →
          useImplUnder $ runWithReplaceImpl initial ev
      }

-- Widget =
--   Pure -- embed ->
--   Immediate -- embed Monad
--   Replace -- Monad + Event, replace widget with sequel when filterMissing
--   AppendOnce -- Monad + Event, leave widget here and put sequel below (multiple firings replace sequel)
--   AppendMultiple -- Monad + Event, leave widget here and put sequel below (multiple firings add sequels)
--
-- Pure <> x -> x simple prepend
-- x <> Pure -> x via fmap
-- Immediate <> Replace -> Replace simple bind
-- Replace <> Immediate -> Replace performEvent
-- Replace <> AppendOnce -> AppendOnce -> internally first replaces and then is AppendOnce widget
-- AppendOnce <> Replace -> AppendOnce -> internally runs the Replace widget once again every time the AppendOnce fires

newtype Widget h t e b = Widget {run ∷ ReflexAction h t e (Event t b)}

instance Functor (Widget h t e) where
  fmap = \f (Widget (ReflexAction act)) →
    Widget $ ReflexAction $ effReader $ \r → withReflex r $ runEffReader r $ fmap f <$> act

instance Handle (h t) ⇒ Applicative (Widget h t e) where
  pure x = Widget $ ReflexAction $ effReader $ \r → reflex r $ (x <$) <$> getPostBuild
  (<*>) = ap

instance Handle (h t) ⇒ Monad (Widget h t e) where
  Widget (ReflexAction act) >>= f = Widget $ ReflexAction $ do
    ev ← act
    effReader $ \r → withReflex r do
      ((), ev') ← runWithReplaceEff r (ReflexAction pass) ((\b → embedReflexAction (f b).run) <$> ev)
      reflex r $ switchHoldPromptOnly never ev'

liftEff ∷ Eff e a → ReflexAction h t e a
liftEff = \act → ReflexAction $ effReader $ const $ useImpl act

newtype ReflexAction h t e a = ReflexAction {run ∷ ∀ ei. EffReader (Reflex h t ei) (ei :& e) a}

instance Functor (ReflexAction h t e) where
  fmap f (ReflexAction act) = ReflexAction $ fmap f act

instance Applicative (ReflexAction h t e) where
  pure x = ReflexAction $ pure x
  ReflexAction f <*> ReflexAction x = ReflexAction $ f <*> x

instance Monad (ReflexAction h t e) where
  ReflexAction act >>= f = ReflexAction $ do
    a ← act
    let ReflexAction act' = f a
    act'

embedReflexAction ∷ Handle (h t) ⇒ ReflexAction h t e b → ReflexAction h t (ei :& e) b
embedReflexAction = \(ReflexAction act) →
  ReflexAction $ effReader $ \r → Internal.inContext $ runEffReader (mapHandle r) act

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
  (_, ev) ← runWithReplaceEff r (ReflexAction pass) in_ev
  pure ev

dynToEv ∷ e :> es ⇒ Reflex h t e → Dynamic t a → Eff es (Event t a)
dynToEv = \r dyn' → reflex r $ do
  pb ← getPostBuild
  pure $ leftmost [updated dyn', current dyn' <@ pb]

dynEffEv ∷ e :> es ⇒ Reflex h t e → Dynamic t (ReflexAction h t es (Event t b)) → Eff es (Event t b)
dynEffEv = \r dyn' → do
  ev ← dynEff r dyn'
  reflex r $ switchHold never ev

data SpiderData t (es ∷ Effects) where
  MkSpiderData
    ∷ HasSpiderTimeline x
    ⇒ { triggerChan ∷ Chan [DSum (EventTriggerRef (SpiderTimeline x)) TriggerInvocation]
      , postBuild ∷ Event (SpiderTimeline x) ()
      , requesterStateHandle ∷ Modify (RequesterState (SpiderTimeline x) (SpiderHostFrame x)) es
      , requesterSelector ∷ EventSelectorInt (SpiderTimeline x) GHC.Any
      }
    → SpiderData (SpiderTimeline x) es
  deriving Handle via OneWayCoercibleHandle (SpiderData t)

instance e <: es ⇒ OneWayCoercible (SpiderData t e) (SpiderData t es) where
  oneWayCoercibleImpl = oneWayCoercibleTrustMe $ \MkSpiderData{triggerChan = t, postBuild = p, requesterStateHandle = rsh, requesterSelector = rs} →
    MkSpiderData
      { triggerChan = t
      , postBuild = p
      , requesterStateHandle = mapHandle rsh
      , requesterSelector = rs
      }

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
performEffEvent r ev = reflexRunSpiderData r.spiderData $ performEvent (liftIO . Internal.unsafeUnEff <$> ev)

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

-- | Reflex Actions
reflexRunSpiderData
  ∷ e :> es
  ⇒ SpiderData t e
  → ( ∀ x
       . (SpiderTimeline x ~ t, HasSpiderTimeline x)
      ⇒ TriggerEventT
          (SpiderTimeline x)
          ( PostBuildT
              (SpiderTimeline x)
              (PerformEventT (SpiderTimeline x) (SpiderHost x))
          )
          r
    )
  → Eff es r
reflexRunSpiderData d@MkSpiderData{} act = do
  preState ← get d.requesterStateHandle
  (ret, postState) ←
    Internal.UnsafeMkEff
      . runPerformEventT d.requesterSelector preState
      . flip runPostBuildT d.postBuild
      . flip runTriggerEventT d.triggerChan
      $ act
  put d.requesterStateHandle postState
  pure ret

runRequesterT
  ∷ EventSelectorInt t GHC.Any
  → RequesterState t request
  → RequesterT t request response m a
  → m (a, RequesterState t request)
runRequesterT requesterSelector preState =
  flip runReaderT requesterSelector
    . flip runStateT preState
    . unRequesterT

runPerformEventT
  ∷ EventSelectorInt (SpiderTimeline x) GHC.Any
  → RequesterState (SpiderTimeline x) (SpiderHostFrame x)
  → PerformEventT (SpiderTimeline x) (SpiderHost w) a
  → IO (a, RequesterState (SpiderTimeline x) (SpiderHostFrame x))
runPerformEventT requesterSelector preState =
  unEventM
    . runSpiderHostFrame
    . runRequesterT requesterSelector preState
    . unPerformEventT
