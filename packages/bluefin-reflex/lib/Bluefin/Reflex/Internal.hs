{-# OPTIONS_GHC -Wno-orphans #-}

module Bluefin.Reflex.Internal
  ( Reflex (..)
  , ReflexAction (..)
  , SpiderData (..)
  , reflexRunSpiderData
  , runRequesterT
  , runPerformEventT
  )
where

import Bluefin.Capability.Modify (Modify, get, put)
import Bluefin.Compound
import Bluefin.Eff
import Bluefin.IO
import Control.Concurrent (Chan)
import Control.Monad (ap)
import Data.Dependent.Sum (DSum)
import GHC.Base qualified as GHC
import Reflex hiding (Reflex, runRequesterT)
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

newtype ReflexAction h t e a = MkReflexAction (∀ ei. EffReader (Reflex h t ei) (ei :& e) a)

instance Functor (ReflexAction h t e) where
  fmap f (MkReflexAction act) = MkReflexAction $ fmap f act

instance Applicative (ReflexAction h t e) where
  pure x = MkReflexAction $ pure x
  (<*>) = ap

instance Monad (ReflexAction h t e) where
  MkReflexAction act >>= f = MkReflexAction $ do
    MkReflexAction a ← f <$> act
    a

data SpiderData t (es ∷ Effects) where
  MkSpiderData
    ∷ HasSpiderTimeline x
    ⇒ { triggerChan ∷ Chan [DSum (EventTriggerRef (SpiderTimeline x)) TriggerInvocation]
      , postBuild ∷ Event (SpiderTimeline x) ()
      , requesterStateHandle ∷ Modify (RequesterState (SpiderTimeline x) (SpiderHostFrame x)) es
      , requesterSelector ∷ EventSelectorInt (SpiderTimeline x) GHC.Any
      , io ∷ IOE es
      }
    → SpiderData (SpiderTimeline x) es
  deriving Handle via OneWayCoercibleHandle (SpiderData t)

instance e <: es ⇒ OneWayCoercible (SpiderData t e) (SpiderData t es) where
  oneWayCoercibleImpl = oneWayCoercibleTrustMe $
    \MkSpiderData{triggerChan, postBuild, requesterStateHandle, requesterSelector, io} →
      MkSpiderData
        { triggerChan
        , postBuild
        , requesterStateHandle = mapHandle requesterStateHandle
        , requesterSelector
        , io = mapHandle io
        }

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
reflexRunSpiderData d@MkSpiderData{io} act = do
  preState ← get d.requesterStateHandle
  (ret, postState) ←
    effIO io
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
