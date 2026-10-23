{ mkDerivation, aeson, base, bluefin, bluefin-reflex, bytestring
, containers, lib, reflex, relude, string-interpolate, text, time
, typed-process, vikunja-tools, wreq
}:
mkDerivation {
  pname = "inbox";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = false;
  isExecutable = true;
  executableHaskellDepends = [
    aeson base bluefin bluefin-reflex bytestring containers reflex
    relude string-interpolate text time typed-process vikunja-tools
    wreq
  ];
  license = "unknown";
  mainProgram = "inbox";
}
