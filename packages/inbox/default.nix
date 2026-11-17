{ mkDerivation, aeson, async, base, bluefin, bluefin-reflex
, bytestring, containers, directory, filepath, fsnotify, github
, http-client, http-types, lib, optics, reflex, relude
, sqlite-simple, status-script, stm, string-interpolate, text, time
, typed-process, vikunja-tools, wreq
}:
mkDerivation {
  pname = "inbox";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = false;
  isExecutable = true;
  executableHaskellDepends = [
    aeson async base bluefin bluefin-reflex bytestring containers
    directory filepath fsnotify github http-client http-types optics
    reflex relude sqlite-simple status-script stm string-interpolate
    text time typed-process vikunja-tools wreq
  ];
  license = "unknown";
  mainProgram = "inbox";
}
