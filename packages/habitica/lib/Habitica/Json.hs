module Habitica.Json (OrEmpty, orEmpty) where

import Data.Aeson (FromJSON (..))
import Relude

{- | A field that stands in for 'mempty' when its JSON key is absent. Needed
because aeson’s Template Haskell deriving has no per-field defaults and only
'Maybe' omits itself out of the box.
-}
newtype OrEmpty a = MkOrEmpty a
  deriving newtype (Show, Eq, Semigroup, Monoid)

instance (FromJSON a, Monoid a) ⇒ FromJSON (OrEmpty a) where
  parseJSON = fmap MkOrEmpty . parseJSON
  omittedField = Just mempty

-- | The wrapped value, i.e. 'mempty' if the key was absent.
orEmpty ∷ OrEmpty a → a
orEmpty (MkOrEmpty value) = value
