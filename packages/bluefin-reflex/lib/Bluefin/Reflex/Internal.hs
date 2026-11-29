module Bluefin.Reflex.Internal
  ( Reflex (..)
  , ReflexAction (..)
  , runAction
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

-- | Reflex effect handle. @root@ is the row the runner was started in: 'Bluefin.Reflex.performEffEvent'
-- payloads and 'Bluefin.Reflex.runWithReplaceEff' replacements run in it on the host thread, under
-- 'Bluefin.Reflex.Dom.runReflexDomServer' possibly concurrently from several networks against the
-- same @root@ handles.
data Reflex a t (root ∷ Effects) (es ∷ Effects) where
  ReflexHandle
    ∷ { spiderData ∷ SpiderData t es
      , payload ∷ a t es
      , runInRoot ∷ ∀ r. (IOE root → Eff root r) → IO r
      , runWithReplaceImpl
          ∷ ∀ r b
           . ReflexAction a t root r
          → Event t (ReflexAction a t root b)
          → Eff es (r, Event t b)
      }
    → Reflex a t root es
  deriving Handle via OneWayCoercibleHandle (Reflex a t root)

instance (Handle (a t), e <: es) ⇒ OneWayCoercible (Reflex a t root e) (Reflex a t root es) where
  oneWayCoercibleImpl = oneWayCoercibleTrustMe $ \ReflexHandle{spiderData, payload, runInRoot, runWithReplaceImpl} →
    ReflexHandle
      { spiderData = mapHandle spiderData
      , payload = mapHandle payload
      , runInRoot
      , runWithReplaceImpl = \initial ev → useImpl (runWithReplaceImpl initial ev)
      }

newtype ReflexAction h t root a = MkReflexAction (∀ ei. EffReader (Reflex h t root ei) (ei :& root) a)

instance Functor (ReflexAction h t root) where
  fmap f (MkReflexAction act) = MkReflexAction $ fmap f act

instance Applicative (ReflexAction h t root) where
  pure x = MkReflexAction $ pure x
  (<*>) = ap

instance Monad (ReflexAction h t root) where
  MkReflexAction act >>= f = MkReflexAction $ do
    MkReflexAction a ← f <$> act
    a

runAction ∷ ReflexAction h t root a → Reflex h t root e → Eff (e :& root) a
runAction = \(MkReflexAction act) r → runEffReader r act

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
