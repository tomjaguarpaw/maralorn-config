module Bluefin.Reflex.Internal
  ( Build (..)
  , BuildAction
  , runAction
  , SpiderData (..)
  , reflexRunSpiderData
  , runRequesterT
  , runPerformEventT
  )
where

import Bluefin.Capability.Modify (Modify, get, put)
import Bluefin.Compound
import Bluefin.DslBuilderEff (DslBuilderEff, runDslBuilderEffMappedArgs)
import Bluefin.Eff
import Bluefin.IO
import Control.Concurrent (Chan)
import Data.Dependent.Sum (DSum)
import GHC.Base qualified as GHC
import Reflex hiding (runRequesterT)
import Reflex.Requester.Base.Internal (RequesterState)
import Reflex.Spider.Internal (HasSpiderTimeline, SpiderHostFrame, runSpiderHostFrame, unEventM)
import Relude hiding (Handle, State, get, put)

-- | Handle for building into a reflex network. @root@ is the row the runner was started in: 'Bluefin.Reflex.performEffEvent'
-- payloads and 'Bluefin.Reflex.runWithReplaceEff' replacements run in it on the host thread, under
-- 'Bluefin.Reflex.Dom.runReflexDomServer' possibly concurrently from several networks against the
-- same @root@ handles.
data Build a t (root ∷ Effects) (es ∷ Effects) where
  MkBuild
    ∷ { spiderData ∷ SpiderData t es
      , payload ∷ a t es
      , ioRoot ∷ IOE root
      -- ^ Retained as a capability so operations can make a runner in a row containing @root@.
      , runWithReplaceImpl ∷ ∀ r b. RunWithReplaceImpl a t root es r b
      -- ^ Supplied by the caller, since this 'Build' can be widened to rows that omit @root@.
      }
    → Build a t root es
  deriving Handle via OneWayCoercibleHandle (Build a t root)

instance (Handle (a t), e <: es) ⇒ OneWayCoercible (Build a t root e) (Build a t root es) where
  oneWayCoercibleImpl = oneWayCoercibleTrustMe $ \MkBuild{spiderData, payload, ioRoot, runWithReplaceImpl} →
    MkBuild
      { spiderData = mapHandle spiderData
      , payload = mapHandle payload
      , ioRoot
      , runWithReplaceImpl = \runInRoot initial ev → useImpl (runWithReplaceImpl runInRoot initial ev)
      }

type BuildAction h t root = DslBuilderEff (Build h t root) root

type RunWithReplaceImpl h t root es r b =
  (∀ x. (IOE root → Eff root x) → IO x)
  → BuildAction h t root r
  → Event t (BuildAction h t root b)
  → Eff es (r, Event t b)

runAction ∷ Handle (h t) ⇒ BuildAction h t root a → Build h t root e → Eff (e :& root) a
runAction action handle = runDslBuilderEffMappedArgs handle action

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
