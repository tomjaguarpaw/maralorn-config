module Bluefin.Dialog.Keys (assignKeys, keyHints) where

import Data.Char (isAlphaNum)
import Data.Text qualified as Text
import Relude

-- | Assign each option a single-key hint, preferring an (alphanumeric) character
-- taken from its own label so hints are mnemonic (e.g. @[y] Yes@, @[n] No@).
-- Collisions and label-less options fall back to the generic 'keyHints' pool.
assignKeys ∷ [(Text, a)] → [(Char, (Text, a))]
assignKeys = go []
 where
  go _ [] = []
  go used (opt@(label, _) : rest) =
    let candidates = preferred label <> keyHints
        key = fromMaybe '?' (find (`notElem` used) candidates)
     in (key, opt) : go (key : used) rest
  preferred = filter isAlphaNum . toString . Text.toLower

-- | Fallback key hints handed out when a label yields no free character.
keyHints ∷ [Char]
keyHints = ['1' .. '9'] <> ['a' .. 'z'] <> ['A' .. 'Z']
