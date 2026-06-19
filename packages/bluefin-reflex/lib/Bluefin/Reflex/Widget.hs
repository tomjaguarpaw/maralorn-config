module Bluefin.Reflex.Widget
  ( Widget (..)
  , runWidget'
  , hideOnFire
  )
where

import Bluefin.Compound
import Bluefin.Eff
import Bluefin.IO
import Bluefin.Internal qualified as Internal
import Bluefin.Reflex
import Control.Monad (ap)
import Reflex
import Relude hiding (Handle, first, (.))

newtype Widget h t e a = MkWidget {run ∷ ReflexAction h t e (Either a (Event t a))}

runWidget' ∷ Widget h t e a → ReflexAction h t e (Event t a)
runWidget' = \w → do
  eith_b ← w.run
  case eith_b of
    Left b → MkReflexAction $ effReader $ \r → withReflex r $ reflex r $ (b <$) <$> now
    Right ev → pure ev

hideOnFire ∷ Handle (h t) ⇒ ReflexAction h t e (Event t a) → ReflexAction h t e (Event t a)
hideOnFire = \act → MkReflexAction $ effReader $ \r → withReflex r $ do
  rec ev ← fst <$> runWithReplaceEff r (embedReflexAction act) (pass <$ ev)
  pure ev

instance Functor (Widget h t e) where
  fmap f (MkWidget act) = MkWidget $ do
    eith_b ← act
    case eith_b of
      Left b → pure $ Left (f b)
      Right ev → MkReflexAction $ effReader $ \r → withReflex r $ pure $ Right $ ffor ev f

instance Handle (h t) ⇒ Applicative (Widget h t e) where
  pure x = MkWidget $ pure $ Left x
  (<*>) = ap

instance Handle (h t) ⇒ Monad (Widget h t e) where
  (>>=) = \(MkWidget f) cont → MkWidget $ do
    eith_b ← f
    case eith_b of
      Left b → (cont b).run
      Right ev_b → do
        MkReflexAction $ effReader $ \r → withReflex r $ do
          ev_eith_c ← fmap snd $ runWithReplaceEff r pass $ ffor ev_b \b → embedReflexAction (cont b).run
          let (ev_left, ev_right) = fanEither ev_eith_c
          reflex r $ Right <$> switchHold ev_left ev_right

embedReflexAction ∷ Handle (h t) ⇒ ReflexAction h t e b → ReflexAction h t (ei :& e) b
embedReflexAction = \(MkReflexAction act) →
  MkReflexAction $ effReader $ \r → Internal.inContext $ runEffReader (mapHandle r) act
