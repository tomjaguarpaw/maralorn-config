{ mkDerivation, aeson, base, bytestring, directory, filepath, lib
, optics, relude, string-interpolate, temporary, text, wreq, zip
}:
mkDerivation {
  pname = "abs-import";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = false;
  isExecutable = true;
  executableHaskellDepends = [
    aeson base bytestring directory filepath optics relude
    string-interpolate temporary text wreq zip
  ];
  license = "unknown";
  mainProgram = "abs-import";
}
