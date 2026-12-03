module Bluefin.Reflex.Widget
  ( Widget (..)
  , runWidget'
  , hideOnFire
  )
where

import Bluefin.Compound (Handle)
import Bluefin.Reflex
import Control.Monad (ap)
import Reflex
import Relude hiding (Handle, first, (.))

newtype Widget h t e a = MkWidget {run ∷ BuildAction h t e (Either a (Event t a))}

runWidget' ∷ Handle (h t) ⇒ Widget h t e a → BuildAction h t e (Event t a)
runWidget' = \w → do
  eith_b ← w.run
  case eith_b of
    Left b → buildAction \r → build r $ (b <$) <$> now
    Right ev → pure ev

hideOnFire ∷ Handle (h t) ⇒ BuildAction h t e (Event t a) → BuildAction h t e (Event t a)
hideOnFire = \act → buildAction \r → do
  rec ev ← fst <$> runWithReplaceEff r act (pass <$ ev)
  pure ev

instance Handle (h t) ⇒ Functor (Widget h t e) where
  fmap f (MkWidget act) = MkWidget $ do
    eith_b ← act
    case eith_b of
      Left b → pure $ Left (f b)
      Right ev → buildAction \_ → pure $ Right $ ffor ev f

instance Handle (h t) ⇒ Applicative (Widget h t e) where
  pure x = MkWidget $ pure $ Left x
  (<*>) = ap

instance Handle (h t) ⇒ Monad (Widget h t e) where
  (>>=) = \(MkWidget f) cont → MkWidget $ do
    eith_b ← f
    case eith_b of
      Left b → (cont b).run
      Right ev_b → do
        buildAction \r → do
          ev_eith_c ← fmap snd $ runWithReplaceEff r pass $ ffor ev_b \b → (cont b).run
          let (ev_left, ev_right) = fanEither ev_eith_c
          build r $ Right <$> switchHold ev_left ev_right
