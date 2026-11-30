{ mkDerivation, base, lib, relude, text }:
mkDerivation {
  pname = "audio-labels";
  version = "0.1.0.0";
  src = ./.;
  libraryHaskellDepends = [ base relude text ];
  license = "unknown";
}
