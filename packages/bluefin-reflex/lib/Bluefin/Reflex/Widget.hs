{-# LANGUAGE ScopedTypeVariables #-}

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

newtype Widget h t e a = MkWidget {run ∷ RunWithReplaceImpl h t → BuildAction h t e (Either a (Event t a))}

runWidgetWith ∷ RunWithReplaceImpl h t → Widget h t e a → BuildAction h t e (Either a (Event t a))
runWidgetWith runWithReplaceImpl (MkWidget act) = act runWithReplaceImpl

runWidget' ∷ Handle (h t) ⇒ RunWithReplaceImpl h t → Widget h t e a → BuildAction h t e (Event t a)
runWidget' = \runWithReplaceImpl (MkWidget act) → do
  eith_b ← act runWithReplaceImpl
  case eith_b of
    Left b → buildAction \r → build r $ (b <$) <$> now
    Right ev → pure ev

hideOnFire
  ∷ ∀ h t e a. Handle (h t) ⇒ RunWithReplaceImpl h t → BuildAction h t e (Event t a) → BuildAction h t e (Event t a)
hideOnFire = \runWithReplaceImpl act → buildAction \r → do
  rec ev ← fst <$> runWithReplaceEff @h @t @e runWithReplaceImpl r act (pass <$ ev)
  pure ev

instance Handle (h t) ⇒ Functor (Widget h t e) where
  fmap f (MkWidget act) = MkWidget $ \runWithReplaceImpl → do
    eith_b ← act runWithReplaceImpl
    case eith_b of
      Left b → pure $ Left (f b)
      Right ev → buildAction \_ → pure $ Right $ ffor ev f

instance Handle (h t) ⇒ Applicative (Widget h t e) where
  pure x = MkWidget $ \_ → pure $ Left x
  (<*>) = ap

instance Handle (h t) ⇒ Monad (Widget h t e) where
  (>>=) = \(MkWidget f) cont → MkWidget $ \runWithReplaceImpl → do
    eith_b ← f runWithReplaceImpl
    case eith_b of
      Left b → runWidgetWith runWithReplaceImpl (cont b)
      Right ev_b → do
        buildAction \r → do
          ev_eith_c ← fmap snd $ runWithReplaceEff @h @t @e runWithReplaceImpl r pass $ ffor ev_b \b → runWidgetWith runWithReplaceImpl (cont b)
          let (ev_left, ev_right) = fanEither ev_eith_c
          build r $ Right <$> switchHold ev_left ev_right
