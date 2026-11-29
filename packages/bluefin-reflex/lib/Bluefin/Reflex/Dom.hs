module Bluefin.Reflex.Dom (Dom, runReflexDomServer, dom, BFWidget, withDom, elAttr, elClass, el, elClss) where

import Bluefin.Capability.Modify (Modify, get, put, runModify)
import Bluefin.Compound
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Reflex
import Bluefin.Reflex.Internal
import Control.Concurrent (Chan)
import Data.Dependent.Sum (DSum)
import Data.String.Interpolate (i)
import Data.Text qualified as Text
import GHC.Base qualified as GHC
import Language.Javascript.JSaddle (JSM)
import Language.Javascript.JSaddle.Warp qualified as Warp
import Reflex hiding (Reflex)
import Reflex qualified
import Reflex.Dom.Core hiding (Reflex, el, elAttr, elClass)
import Reflex.Dom.Core qualified as Dom
import Reflex.Requester.Base.Internal (RequesterState)
import Reflex.Spider.Internal (SpiderHostFrame)
import Relude hiding (Handle, State, get, put, runState)
import Relude.Monad.Reexport qualified as MTL
import Say (say)
import Unsafe.Coerce (unsafeCoerce)

data Dom t (es ∷ Effects) where
  DomHandle
    ∷ { env ∷ HydrationDomBuilderEnv DomTimeline (DomCoreWidget x)
      , jsContext ∷ JSContextSingleton x
      , jsmRequesterState ∷ Modify (RequesterState DomTimeline JSM) es
      , requesterSelector ∷ EventSelectorInt DomTimeline GHC.Any
      }
    → Dom (SpiderTimeline Global) es
  deriving Handle via OneWayCoercibleHandle (Dom t)

instance e <: es ⇒ OneWayCoercible (Dom t e) (Dom t es) where
  oneWayCoercibleImpl = oneWayCoercibleTrustMe $ \DomHandle{env, jsContext, jsmRequesterState, requesterSelector} →
    DomHandle{env, jsContext, jsmRequesterState = mapHandle jsmRequesterState, requesterSelector}

type BFWidget es a = ∀ t e. Reflex.Reflex t ⇒ Reflex Dom t e → Eff (e :& es) a

type BFPartWidget t es a = ∀ e. Reflex.Reflex t ⇒ Reflex Dom t e → Eff (e :& es) a

type BFWidgetIntern es a = ∀ e. Reflex Dom (SpiderTimeline Global) e → Eff (e :& es) a

runReflexDom
  ∷ ei :> es
  ⇒ (JSM () → IO ())
  → BFWidget es ()
  → BFWidget es ()
  → IOE ei
  → Eff es ()
runReflexDom = \runner html_head body io → withEffToIO_ io \runInIO →
  runner $
    mainWidgetWithHead (inWidget io runInIO html_head) (inWidget io runInIO body)

withDom
  ∷ e :> es
  ⇒ Reflex Dom t e
  → (∀ m r. (DomBuilder t m, MonadReflex t m) ⇒ m r → m r)
  → BFPartWidget t es a
  → Eff es a
withDom = \r@ReflexHandle{payload = DomHandle{}, spiderData = MkSpiderData{io}} runner inner → do
  withEffToIO_ io \runInIO → runInIO $ runWithDomData r (runner (inWidget io runInIO inner))

elAttr ∷ e :> es ⇒ Reflex Dom t e → Text → Map Text Text → BFPartWidget t es a → Eff es a
elAttr r t attr = withDom r (Dom.elAttr t attr)

elClass ∷ e :> es ⇒ Reflex Dom t e → Text → Text → BFPartWidget t es a → Eff es a
elClass r t cls inner = elAttr r t ("class" =: cls) inner

elClss ∷ e :> es ⇒ Reflex Dom t e → Text → [Text] → BFPartWidget t es a → Eff es a
elClss r tg clss = elClass r tg (Text.unwords clss)

el ∷ e :> es ⇒ Reflex Dom t e → Text → BFWidget es a → Eff es a
el r t inner = elAttr r t mempty inner

inWidget
  ∷ ∀ es a eio
   . eio <: es
  ⇒ IOE eio
  → (∀ r. Eff es r → IO r)
  → BFWidgetIntern es a
  → (∀ x. Widget x a)
inWidget = \io runInIO act → do
  env ← unsafeHydrationDomBuilderT ask
  jsmRequesterPre ← unsafeHydrationDomBuilderT . lift . RequesterT $ MTL.get
  jsContext ← unsafeHydrationDomBuilderT . lift . RequesterT . lift . lift . lift . lift . WithJSContextSingleton $ ask
  requesterPre ←
    unsafeHydrationDomBuilderT . lift . RequesterT . lift . lift . lift . lift . lift . PerformEventT . RequesterT $ MTL.get
  reflexRequesterSelector ←
    unsafeHydrationDomBuilderT
      . lift
      . RequesterT
      . lift
      . lift
      . lift
      . lift
      . lift
      . PerformEventT
      . RequesterT
      . lift
      $ ask
  domRequesterSelector ← unsafeHydrationDomBuilderT . lift . RequesterT . lift $ ask
  triggerChan ← unsafeHydrationDomBuilderT . lift . RequesterT . lift . lift . TriggerEventT $ ask
  postBuild ← getPostBuild
  ((a, jsmRequesterPost), requesterPost) ← liftIO $ runInIO do
    runModify requesterPre \requesterStateHandle → runModify jsmRequesterPre \jsmRequesterState →
      let
        io' = mapHandle io
        r =
          ReflexHandle
            { spiderData =
                MkSpiderData
                  { postBuild
                  , requesterStateHandle = mapHandle requesterStateHandle
                  , triggerChan
                  , requesterSelector = reflexRequesterSelector
                  , io = io'
                  }
            , payload =
                mapHandle $
                  DomHandle
                    { env
                    , jsmRequesterState = jsmRequesterState
                    , jsContext
                    , requesterSelector = domRequesterSelector
                    }
            , runWithReplaceImpl = \initial ev → withEffToIO_ io' \runInIO' → runInIO' $ runWithDomData r do
                runWithReplace (actionInWidget io' runInIO' initial) (actionInWidget io' runInIO' <$> ev)
            }
       in
        useImplIn act r
  unsafeHydrationDomBuilderT . lift . RequesterT $ MTL.put jsmRequesterPost
  unsafeHydrationDomBuilderT
    . lift
    . RequesterT
    . lift
    . lift
    . lift
    . lift
    . lift
    . PerformEventT
    . RequesterT
    $ MTL.put requesterPost
  pure a

actionInWidget
  ∷ (eio <: e, es <: e) ⇒ IOE eio → (∀ r. Eff e r → IO r) → ReflexAction Dom (SpiderTimeline Global) es a → Widget x a
actionInWidget = \io runInIO (MkReflexAction a) → inWidget io runInIO (\r → useImplUnder $ runEffReader r a)

-- runReflexDomGUI
--   :: ei :> es
--   => BFWidget es ()
--   -> BFWidget es ()
--   -> IOE ei
--   -> Eff es ()
-- runReflexDomGUI = runReflexDom GTK.run

runReflexDomServer
  ∷ ei :> es
  ⇒ Int
  → BFWidget es ()
  → BFWidget es ()
  → IOE ei
  → Eff es ()
runReflexDomServer = \port → runReflexDom \app → do
  liftIO $ say [i|Server is running on http://localhost:#{port} …|]
  Warp.run port app

unsafeUnHydrationDomBuilderT
  ∷ HydrationDomBuilderT s t m a → ReaderT (HydrationDomBuilderEnv t m) (RequesterT t JSM Identity (TriggerEventT t m)) a
unsafeUnHydrationDomBuilderT = unsafeCoerce

unsafeHydrationDomBuilderT
  ∷ ReaderT (HydrationDomBuilderEnv t m) (RequesterT t JSM Identity (TriggerEventT t m)) a → HydrationDomBuilderT s t m a
unsafeHydrationDomBuilderT = unsafeCoerce

runWithDomData
  ∷ ∀ t e es r. e :> es ⇒ Reflex Dom t e → (∀ x. Widget x r) → Eff es r
runWithDomData ReflexHandle{spiderData, payload = d@(DomHandle env con _ _)} act = do
  modifyM @es d.jsmRequesterState \jsmPreState →
    modifyM @es (spiderData.requesterStateHandle) \preState →
      effIO spiderData.io $
        runWidget
          act
          spiderData.requesterSelector
          d.requesterSelector
          con
          spiderData.postBuild
          spiderData.triggerChan
          env
          jsmPreState
          preState

dom
  ∷ ∀ t e es r
   . e :> es
  ⇒ Reflex Dom t e
  → (∀ m. (MonadWidget t m, MonadReflex t m) ⇒ m r)
  → Eff es r
dom rd@ReflexHandle{payload = DomHandle{}} act = runWithDomData rd act

modifyM ∷ ∀ ein st e s r. (st :> e, ein :> e) ⇒ Modify s st → (s → Eff ein (r, s)) → Eff e r
modifyM st act = do
  preState ← get st
  (ret, postState) ← useImpl $ act preState
  put st postState
  pure ret

runWidget
  ∷ Widget x r
  → EventSelectorInt DomTimeline GHC.Any
  → EventSelectorInt DomTimeline GHC.Any
  → JSContextSingleton x
  → Event DomTimeline ()
  → Chan [DSum (EventTriggerRef DomTimeline) TriggerInvocation]
  → HydrationDomBuilderEnv
      DomTimeline
      ( PostBuildT
          DomTimeline
          (WithJSContextSingleton x (PerformEventT DomTimeline DomHost))
      )
  → RequesterState DomTimeline JSM
  → RequesterState DomTimeline (SpiderHostFrame Global)
  → IO ((r, RequesterState DomTimeline JSM), (RequesterState DomTimeline (SpiderHostFrame Global)))
runWidget act reflexEventSelector domEventSelector con postBuild triggerChan domBuilderEnv jsmPreState preState = do
  runPerformEventT reflexEventSelector preState
    . runJSContext con
    . flip runPostBuildT postBuild
    . flip runTriggerEventT triggerChan
    . Bluefin.Reflex.Internal.runRequesterT domEventSelector jsmPreState
    . flip runReaderT domBuilderEnv
    . unsafeUnHydrationDomBuilderT
    $ act

runJSContext ∷ JSContextSingleton x → WithJSContextSingleton x m a → m a
runJSContext context = flip runReaderT context . unWithJSContextSingleton
