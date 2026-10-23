{ mkDerivation, base, bluefin, bluefin-reflex, containers, lib
, reflex, relude, string-interpolate, text
}:
mkDerivation {
  pname = "inbox";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = false;
  isExecutable = true;
  executableHaskellDepends = [
    base bluefin bluefin-reflex containers reflex relude
    string-interpolate text
  ];
  license = "unknown";
  mainProgram = "inbox";
}
