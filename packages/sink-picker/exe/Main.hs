{-# LANGUAGE Arrows #-}

{- | @sink-picker@ — discover the currently-available audio outputs, let the user
pick one, then activate it and tear everything else down.

An \"output\" is heterogeneous: local card ports (internal speakers,
headphones, HDMI/DisplayPort displays), paired Bluetooth devices that are only
materialised once connected, and a PulseAudio tunnel to a remote server. The
tool unifies them behind a single 'Bluefin.Dialog' selection.
-}
module Main (main) where

import Bluefin.Dialog (App, effectIO, query, select)
import Bluefin.Dialog.Term (runTermDialog)
import Bluefin.Eff (runEff)
import Bluefin.IO (IOE)
import Control.Concurrent (threadDelay)
import Control.Exception (try)
import Data.Aeson (FromJSON (parseJSON), Value (String), eitherDecode, withObject, (.!=), (.:), (.:?))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Reflex qualified
import Relude
import Shh (Proc, (|>))
import Shh qualified

-- * Static, machine-independent configuration

{- | Known Bluetooth audio devices as @(label, MAC)@. Offered when the device is
paired (whether or not it is currently connected).
-}
knownBluetooth ∷ [(Text, Text)]
knownBluetooth =
  [ ("Earplugs", "B0:38:E2:FD:A3:74")
  , ("Overears", "E8:EE:CC:25:66:C3")
  ]

-- | Remote PulseAudio server we can tunnel to, and the label it gets in the menu.
tunnelServer, tunnelLabel ∷ Text
tunnelServer = "athene"
tunnelLabel = "Boxen"

{- | Substring → friendly-label table, shared in spirit with the @aliases@ list in
@status-script@'s @StatusScript.Modules.Audio@. Matched against
@\<card description\> \<port description\>@.
-}
aliases ∷ [(Text, Text)]
aliases =
  [ ("Q30", "Overears")
  , ("athene", "Boxen")
  , ("HDA ATI HDMI", "Monitor")
  , ("Audio Controller HDMI", "Monitor")
  , ("Audio Controller Speaker", "Intern")
  , ("DisplayPort 2 Output", "Monitor")
  , ("DisplayPort 1 Output", "Monitor")
  , ("DisplayPort 3 Output", "Monitor")
  , ("Panasonic-TV", "TV")
  , ("HDMI", "HDMI")
  , ("Headphones", "Kopfhörer Klinke")
  , ("Speaker", "Intern")
  , ("Built-in Audio", "Intern")
  ]

-- * Output model

-- | A selectable audio output.
data Output
  = -- | A port on a local sound card (internal speaker/headphones, HDMI/DP).
    LocalPort {card ∷ Text, profile ∷ Text, portName ∷ Text}
  | -- | A paired Bluetooth device, connected on demand.
    BluetoothDevice {mac ∷ Text}
  | -- | A @module-tunnel-sink@ to a remote PulseAudio server.
    Tunnel {server ∷ Text}
  deriving stock Show

-- * @pactl --format=json@ decoding (only the fields we use)

data Card = MkCard
  { name ∷ Text
  , activeProfile ∷ Maybe Text
  , cardDesc ∷ Text
  , ports ∷ Map Text Port
  }

instance FromJSON Card where
  parseJSON = withObject "Card" \o → do
    name ← o .: "name"
    activeProfile ← o .:? "active_profile"
    props ← o .:? "properties" .!= (mempty ∷ Map Text Value)
    ports ← o .:? "ports" .!= mempty
    pure MkCard{name, activeProfile, cardDesc = lookupStr "device.description" props, ports}

data Port = MkPort
  { description ∷ Text
  , portType ∷ Text
  , availability ∷ Text
  , profiles ∷ [Text]
  }

instance FromJSON Port where
  parseJSON = withObject "Port" \o → do
    description ← o .:? "description" .!= ""
    portType ← o .:? "type" .!= ""
    availability ← o .:? "availability" .!= ""
    profiles ← o .:? "profiles" .!= []
    pure MkPort{description, portType, availability, profiles}

data Sink = MkSink {name ∷ Text, portNames ∷ [Text]}

instance FromJSON Sink where
  parseJSON = withObject "Sink" \o → do
    name ← o .: "name"
    ports ← o .:? "ports" .!= []
    portNames ← traverse (withObject "Port" (.: "name")) ports
    pure MkSink{name, portNames}

newtype SinkInput = MkSinkInput {index ∷ Int}

instance FromJSON SinkInput where
  parseJSON = withObject "SinkInput" \o → MkSinkInput <$> o .: "index"

lookupStr ∷ Text → Map Text Value → Text
lookupStr key m = case Map.lookup key m of
  Just (String s) → s
  _ → ""

-- * Shelling out

cmd ∷ Text → [Text] → Proc ()
cmd c args = Shh.mkProc (encodeUtf8 c) (map encodeUtf8 args)

-- | Discard both stdout and stderr.
quiet ∷ Proc a → Proc a
quiet p = p Shh.&> Shh.devNull Shh.&!> Shh.devNull

-- | Run a command silently, ignoring a non-zero exit (best-effort activation/teardown).
runIgnore ∷ Text → [Text] → IO ()
runIgnore c args = Shh.ignoreFailure (quiet (cmd c args))

{- | Capture stdout, decoding the JSON document or returning @[]@ on failure
(a non-zero exit or unparseable output).
-}
captureJSON ∷ FromJSON a ⇒ Text → [Text] → IO [a]
captureJSON c args = do
  out ← try @SomeException (cmd c args |> Shh.captureTrim ∷ IO LByteString)
  case eitherDecode =<< first displayException out of
    Right xs → pure xs
    Left err → putTextLn ("sink-picker: konnte " <> unwords (c : args) <> " nicht lesen: " <> toText err) >> pure []

listCards ∷ IO [Card]
listCards = captureJSON "pactl" ["--format=json", "list", "cards"]

listSinks ∷ IO [Sink]
listSinks = captureJSON "pactl" ["--format=json", "list", "sinks"]

listSinkInputs ∷ IO [SinkInput]
listSinkInputs = captureJSON "pactl" ["--format=json", "list", "sink-inputs"]

-- * Detection

-- | The outputs worth offering right now.
detect ∷ IO [(Text, Output)]
detect = do
  cards ← listCards
  let locals = concatMap localOutputs cards
  bts ← filterM (isPaired . snd) knownBluetooth
  reachable ← atheneReachable
  pure
    . dedupLabels
    $ locals
      <> [(label, BluetoothDevice m) | (label, m) ← bts]
      <> [(tunnelLabel, Tunnel tunnelServer) | reachable]

-- | The available output ports of a single (non-Bluetooth) card.
localOutputs ∷ Card → [(Text, Output)]
localOutputs c
  | "bluez" `Text.isInfixOf` c.name = [] -- Bluetooth handled separately.
  | "Dock" `Text.isInfixOf` c.cardDesc = [] -- The dock's outputs are not interesting.
  | otherwise =
      [ (aliasLabel (c.cardDesc <> " " <> p.description), LocalPort{card = c.name, profile = prof, portName})
      | (portName, p) ← Map.toList c.ports
      , isOutputPort portName p
      , isAvailable p
      , prof ← maybeToList (profileFor p)
      ]

isOutputPort ∷ Text → Port → Bool
isOutputPort key p =
  p.portType /= "Mic"
    && not ("[In]" `Text.isInfixOf` key)
    && not ("input" `Text.isInfixOf` Text.toLower key)

isAvailable ∷ Port → Bool
isAvailable p = p.availability `elem` ["available", "availability unknown"]

-- | First non-@off@ profile that exposes the port — set this to materialise it.
profileFor ∷ Port → Maybe Text
profileFor p = find (/= "off") p.profiles

aliasLabel ∷ Text → Text
aliasLabel raw = maybe (Text.strip raw) snd (find (\(k, _) → k `Text.isInfixOf` raw) aliases)

{- | Disambiguate equal labels by appending a counter, so single-key select stays
unambiguous.
-}
dedupLabels ∷ [(Text, a)] → [(Text, a)]
dedupLabels = go mempty
 where
  go _ [] = []
  go seen ((label, x) : rest) =
    let candidates = label : [label <> " (" <> show n <> ")" | n ← [(2 ∷ Int) ..]]
        unique = fromMaybe label (find (`Set.notMember` seen) candidates)
     in (unique, x) : go (Set.insert unique seen) rest

isPaired ∷ Text → IO Bool
isPaired m = do
  res ← try @SomeException (cmd "bluetoothctl" ["info", m] |> Shh.captureTrim)
  pure case res of
    Right out → "Paired: yes" `Text.isInfixOf` decodeUtf8 (out ∷ LByteString)
    Left _ → False

atheneReachable ∷ IO Bool
atheneReachable = do
  res ← try @SomeException (cmd "ping" ["-c1", "-W1", "-q", tunnelServer] |> Shh.captureTrim)
  pure (isRight (res ∷ Either SomeException LByteString))

-- * Activation

{- | Make the chosen output the default sink, move every running stream to it,
then tear down all other outputs.
-}
activate ∷ Output → IO ()
activate target =
  materialize target >>= \case
    Nothing → putTextLn ("sink-picker: konnte Ausgabe nicht aktivieren: " <> show target)
    Just sink → do
      runIgnore "pactl" ["set-default-sink", sink]
      moveAllInputs sink
      teardown target

-- | Ensure the target sink exists and return its name.
materialize ∷ Output → IO (Maybe Text)
materialize = \case
  LocalPort{card, profile, portName} → do
    runIgnore "pactl" ["set-card-profile", card, profile]
    sink ← retry 20 (findSinkByPort portName)
    whenJust sink \s → runIgnore "pactl" ["set-sink-port", s, portName]
    pure sink
  BluetoothDevice{mac} →
    findBluezSink mac >>= \case
      Just s → pure (Just s)
      Nothing → withNewSink (runIgnore "bluetoothctl" ["connect", mac])
  Tunnel{server} → do
    runIgnore "pactl" ["unload-module", "module-tunnel-sink"]
    withNewSink (runIgnore "pactl" ["load-module", "module-tunnel-sink", "server=" <> server])

{- | Disconnect other Bluetooth devices, unload a now-unused tunnel, and switch
every now-unused local output card (internal analog, HDMI/DisplayPort, …) off,
so only the chosen output is left producing sound.
-}
teardown ∷ Output → IO ()
teardown target = do
  forM_ knownBluetooth \(_, m) →
    unless (target `isBluetoothFor` m) (runIgnore "bluetoothctl" ["disconnect", m])
  unless (isTunnel target) (runIgnore "pactl" ["unload-module", "module-tunnel-sink"])
  cards ← listCards
  forM_ cards \c →
    when
      (isLocalOutputCard c && not (targetUsesCard c.name))
      (runIgnore "pactl" ["set-card-profile", c.name, "off"])
 where
  isBluetoothFor (BluetoothDevice m') m = m' == m
  isBluetoothFor _ _ = False
  isTunnel Tunnel{} = True
  isTunnel _ = False
  targetUsesCard n = case target of
    LocalPort{card} → card == n
    _ → False
  -- A non-Bluetooth, non-dock card that exposes at least one output port; these
  -- are exactly the cards behind 'localOutputs', so switching them off silences
  -- HDMI/DisplayPort and internal speakers/headphones alike.
  isLocalOutputCard c =
    not ("bluez" `Text.isInfixOf` c.name)
      && not ("Dock" `Text.isInfixOf` c.cardDesc)
      && any (uncurry isOutputPort) (Map.toList c.ports)

moveAllInputs ∷ Text → IO ()
moveAllInputs sink = do
  inputs ← listSinkInputs
  forM_ inputs \si → runIgnore "pactl" ["move-sink-input", show si.index, sink]

findSinkByPort ∷ Text → IO (Maybe Text)
findSinkByPort port = do
  sinks ← listSinks
  pure ((.name) <$> find (\s → port `elem` s.portNames) sinks)

findBluezSink ∷ Text → IO (Maybe Text)
findBluezSink m = do
  sinks ← listSinks
  let prefix = "bluez_output." <> Text.replace ":" "_" m
  pure ((.name) <$> find (\s → prefix `Text.isPrefixOf` s.name) sinks)

{- | Run an action, then poll (100 ms steps, ~10 s) for a sink that did not exist
before — used for connection/module loads whose sink name we cannot predict.
-}
withNewSink ∷ IO () → IO (Maybe Text)
withNewSink act = do
  before ← Set.fromList . map (.name) <$> listSinks
  act
  go before (100 ∷ Int)
 where
  go _ 0 = pure Nothing
  go before n = do
    sinks ← listSinks
    case filter ((`Set.notMember` before) . (.name)) sinks of
      (s : _) → pure (Just s.name)
      [] → threadDelay 100_000 >> go before (n - 1)

-- | Retry an @IO (Maybe a)@ up to @n@ times in 100 ms steps.
retry ∷ Int → IO (Maybe a) → IO (Maybe a)
retry n act
  | n <= 0 = act
  | otherwise =
      act >>= \case
        Just x → pure (Just x)
        Nothing → threadDelay 100_000 >> retry (n - 1) act

-- * Entry point

app ∷ Reflex.Reflex t ⇒ IOE e → [(Text, Output)] → App e t
app io outs = proc () → do
  chosen ← query ⤙ select "Audio-Ausgabe wählen" outs
  effectIO io activate ⤙ chosen

main ∷ IO ()
main = do
  args ← getArgs
  outs ← detect
  case (args, outs) of
    -- @--list@ just prints what would be offered (handy for debugging, no TTY needed).
    (["--list"], _) → forM_ outs \(label, o) → putTextLn (label <> "\t" <> show o)
    -- @--select LABEL@ activates a named output without the menu (scriptable / bindable).
    (["--select", wanted], _) → case snd <$> find ((== toText wanted) . fst) outs of
      Just o → activate o
      Nothing → putTextLn ("sink-picker: keine verfügbare Ausgabe namens " <> toText wanted)
    (_, []) → putTextLn "sink-picker: keine Audio-Ausgaben verfügbar."
    _ → runEff \io → runTermDialog io True (app io outs)
