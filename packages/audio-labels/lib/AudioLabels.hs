-- | Friendly names for audio devices, shared by sink-picker and status-script.
module AudioLabels (audioLabel) where

import Data.Text qualified as Text
import Relude

-- | The label of the first 'aliases' key that occurs in a device description,
-- else the description itself.
audioLabel ∷ Text → Text
audioLabel raw = maybe (Text.strip raw) snd (find (\(k, _) → k `Text.isInfixOf` raw) aliases)

-- | Substring → label; the first match wins, so order matters.
aliases ∷ [(Text, Text)]
aliases =
  [ ("Dock USB Audio Analog", "Boxen")
  , ("Q30", "Overears")
  , ("USB PnP Audio Device", "USB Mic")
  , ("athene", "Wohnzimmer")
  , ("Panasonic-TV", "TV")
  , ("DisplayPort", "Monitor")
  , ("HDMI", "Monitor")
  , ("Audio Controller Speaker", "Intern")
  , ("Audio Controller Digital Microphone", "Intern")
  , ("Headphones", "Kopfhörer Klinke")
  , ("Speaker", "Intern")
  , ("Built-in Audio", "Intern")
  , ("Dock", "Dock")
  , ("Dummy Output", "No Output")
  ]
