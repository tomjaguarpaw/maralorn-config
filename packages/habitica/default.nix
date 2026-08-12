{ mkDerivation, aeson, aeson-optics, base, bluefin
, bluefin-internal, containers, http-client, http-types, lib
, matrix-client, optics, random, relude, string-interpolate, text
, time, wai, warp, wreq
}:
mkDerivation {
  pname = "habitica";
  version = "0.1.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [
    aeson aeson-optics base bluefin bluefin-internal optics relude
    string-interpolate text time wreq
  ];
  executableHaskellDepends = [
    aeson aeson-optics base bluefin bluefin-internal containers
    http-client http-types matrix-client optics random relude
    string-interpolate text time wai warp wreq
  ];
  license = "unknown";
}
