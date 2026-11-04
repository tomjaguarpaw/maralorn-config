{ mkDerivation, aeson, base, bluefin, bluefin-reflex, bytestring
, containers, directory, filepath, http-client, http-types, lib
, optics, reflex, relude, safe-exceptions, sqlite-simple
, status-script, string-interpolate, text, time, typed-process
, vikunja-tools, wreq
}:
mkDerivation {
  pname = "inbox";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = false;
  isExecutable = true;
  executableHaskellDepends = [
    aeson base bluefin bluefin-reflex bytestring containers directory
    filepath http-client http-types optics reflex relude
    safe-exceptions sqlite-simple status-script string-interpolate text
    time typed-process vikunja-tools wreq
  ];
  license = "unknown";
  mainProgram = "inbox";
}
