{ mkDerivation, aeson, base, bluefin, bluefin-internal
, bluefin-reflex, bytestring, containers, lib, reflex, relude, shh
, string-interpolate, text
}:
mkDerivation {
  pname = "sink-picker";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = false;
  isExecutable = true;
  executableHaskellDepends = [
    aeson base bluefin bluefin-internal bluefin-reflex bytestring
    containers reflex relude shh string-interpolate text
  ];
  license = "unknown";
  mainProgram = "sink-picker";
}
