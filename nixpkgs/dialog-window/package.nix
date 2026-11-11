{
  lib,
  stdenvNoCC,
  wrapGAppsHook4,
  gobject-introspection,
  makeWrapper,
  gjs,
  gtk4,
  webkitgtk_6_0,
  glib-networking,
}:
stdenvNoCC.mkDerivation {
  pname = "dialog-window";
  version = "0.1";
  src = ./dialog-window.js;
  dontUnpack = true;
  nativeBuildInputs = [
    wrapGAppsHook4
    gobject-introspection
    makeWrapper
  ];
  buildInputs = [
    gjs
    gtk4
    webkitgtk_6_0
    glib-networking
  ];
  installPhase = ''
    runHook preInstall
    install -Dm644 $src $out/share/dialog-window/dialog-window.js
    makeWrapper ${lib.getExe gjs} $out/bin/dialog-window \
      --add-flags "-m $out/share/dialog-window/dialog-window.js"
    runHook postInstall
  '';
  meta.mainProgram = "dialog-window";
}
