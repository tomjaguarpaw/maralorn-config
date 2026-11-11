{
  lib,
  stdenvNoCC,
  wrapGAppsHook4,
  gobject-introspection,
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
  dontWrapGApps = true;
  nativeBuildInputs = [
    wrapGAppsHook4
    gobject-introspection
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
    runHook postInstall
  '';
  preFixup = ''
    makeWrapper ${lib.getExe gjs} $out/bin/dialog-window \
      "''${gappsWrapperArgs[@]}" \
      --add-flags "-m $out/share/dialog-window/dialog-window.js"
  '';
  meta.mainProgram = "dialog-window";
}
