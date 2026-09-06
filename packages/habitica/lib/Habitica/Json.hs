module Habitica.Json (OrEmpty, orEmpty, singleFieldOptions) where

import Data.Aeson
  ( FromJSON (..)
  , Options
  , SumEncoding (ObjectWithSingleField)
  , camelTo2
  , constructorTagModifier
  , defaultOptions
  , sumEncoding
  )
import Relude

-- | A field that stands in for 'mempty' when its JSON key is absent. Needed
-- because aeson’s Template Haskell deriving has no per-field defaults and only
-- 'Maybe' omits itself out of the box.
newtype OrEmpty a = MkOrEmpty a
  deriving newtype (Show, Eq, Semigroup, Monoid)

instance (FromJSON a, Monoid a) ⇒ FromJSON (OrEmpty a) where
  parseJSON = fmap MkOrEmpty . parseJSON
  omittedField = Just mempty

-- | The wrapped value, i.e. 'mempty' if the key was absent.
orEmpty ∷ OrEmpty a → a
orEmpty (MkOrEmpty value) = value

-- | Encodes a sum type as @{"constructor": contents}@ with a lowercased tag, so
-- that a variant reads as one attribute in the Nix that generates the config.
singleFieldOptions ∷ Options
singleFieldOptions =
  defaultOptions
    { sumEncoding = ObjectWithSingleField
    , constructorTagModifier = camelTo2 '_'
    }
