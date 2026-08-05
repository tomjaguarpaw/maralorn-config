{ mkDerivation, aeson, aeson-optics, base, bluefin
, bluefin-internal, lib, optics, relude, string-interpolate, text
, time, wreq
}:
mkDerivation {
  pname = "habitica";
  version = "0.1.0.0";
  src = ./.;
  libraryHaskellDepends = [
    aeson aeson-optics base bluefin bluefin-internal optics relude
    string-interpolate text time wreq
  ];
  license = "unknown";
}
