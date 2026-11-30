{
  lib,
  config,
  pkgs,
  ...
}:
let
  cmarker = pkgs.unstable.typstPackages.cmarker;
  pageSetup = "#set page(width: 17cm, height: auto, margin: 1cm)";
  placeholder = pkgs.runCommand "markdown-view-placeholder.pdf" { } ''
    ${lib.getExe pkgs.typst} compile ${pkgs.writeText "markdown-view-placeholder.typ" pageSetup} $out
  '';
  wrapper = pkgs.writeText "markdown-view.typ" ''
    #import "@preview/cmarker:${cmarker.version}"
    ${pageSetup}
    #set par(leading: 0.91em, spacing: 1.57em, justify: true)
    #show heading: set text(font: "Libertinus Sans")
    #show heading: set par(leading: 0.4em)
    #show heading: set block(above: 1.6em, below: 1.3em)
    #show raw: set text(font: "Inconsolata")
    #show raw.line: it => box(it)
    #show raw.where(block: true): it => context layout(size => {
      let m = measure(it)
      if m.width > size.width {
        scale(size.width / m.width * 100%, reflow: true, origin: top + left, it)
      } else {
        it
      }
    })
    #show link: set text(fill: rgb("#1830c0"))
    #cmarker.render(
      read(sys.inputs.md),
      scope: (image: (source, ..args) => image(sys.inputs.dir + "/" + source, ..args)),
    )
  '';
  markdown-view = pkgs.writeShellApplication {
    name = "markdown-view";
    runtimeInputs = [
      pkgs.coreutils
      pkgs.inotify-tools
      (pkgs.typst.withPackages (_: [ cmarker ]))
      config.programs.zathura.package
    ];
    text = ''
      md=$(realpath "$1")
      tmp=$(mktemp -d)
      pdf="$tmp/$(basename "$md" .md).pdf"
      install -m 644 ${placeholder} "$pdf"
      {
        inotifywait -qq -e open "$pdf"
        exec typst watch --root / --input "md=$md" --input "dir=$(dirname "$md")" ${wrapper} "$pdf"
      } &>/dev/null &
      watcher=$!
      trap 'kill "$watcher" 2>/dev/null || true; rm -rf "$tmp"' EXIT
      zathura "$pdf"
    '';
  };
in
{
  xdg = {
    configFile."mimeapps.list".force = true;
    enable = true;
    mime.enable = true;
    desktopEntries.markdown-view = {
      name = "Markdown viewer";
      exec = "${lib.getExe markdown-view} %f";
      mimeType = [ "text/markdown" ];
    };
    desktopEntries.neomutt =
      let
        handler = pkgs.writeShellScript "mailto-handler" ''
          exec ${lib.getExe config.programs.neomutt.package} "''${1/mailto:\?/mailto:read@maralorn.de?}"
        '';
      in
      {
        name = "Neomutt";
        genericName = "Mail client";
        exec = "${config.home.sessionVariables.TERMINAL} ${handler} %U";
        categories = [
          "Network"
          "Email"
        ];
        mimeType = [ "x-scheme-handler/mailto" ];
      };
    mimeApps = {
      enable = true;
      defaultApplications = {
        "x-scheme-handler/mailto" = [ "neomutt.desktop" ];
        "application/pdf" = [ "org.gnome.Papers.desktop" ];
        "text/markdown" = [ "markdown-view.desktop" ];
        "x-scheme-handler/http" = [ "firefox.desktop" ];
        "x-scheme-handler/https" = [ "firefox.desktop" ];
        "x-scheme-handler/chrome" = [ "firefox.desktop" ];
        "text/html" = [ "firefox.desktop" ];
        "application/x-extension-htm" = [ "firefox.desktop" ];
        "application/x-extension-html" = [ "firefox.desktop" ];
        "application/x-extension-shtml" = [ "firefox.desktop" ];
        "application/xhtml+xml" = [ "firefox.desktop" ];
        "application/x-extension-xhtml" = [ "firefox.desktop" ];
        "application/x-extension-xht" = [ "firefox.desktop" ];
      };
    };
    userDirs = {
      enable = true;
      createDirectories = false;
      desktop = "$HOME";
      download = "$HOME";
      documents = "$HOME/media/documents/aktuell/";
      music = "$HOME/media/audio";
      pictures = "$HOME/media/images";
      videos = "$HOME/media/video";
    };
  };
  programs.chromium = {
    enable = true;
    # Claude in Chrome, which Claude Code reaches through Anthropic's relay
    extensions = [ "fcoeoabgfenejglbffodgkkbkcdhcgfn" ];
  };
  programs.zathura = {
    enable = true;
    options.adjust-open = "width";
  };
  home = {
    sessionVariables.NIXOS_OZONE_WL = "1";
    packages = builtins.attrValues {
      mic-check = pkgs.writeShellScriptBin "mic-check" ''
        echo "Activating loopback!"
        ${pkgs.pulseaudio}/bin/pactl load-module module-loopback
        echo "Can your hear yourself? Fix audio setup! Then press enter …"
        read
        echo "Deactivating loopback!"
        ${pkgs.pulseaudio}/bin/pactl unload-module module-loopback
        echo "Continuing …"
      '';

      inherit markdown-view;

      inherit (pkgs)
        dialog-window

        # web
        mumble
        upower
        speedtest-cli
        acpi
        xbacklight

        # tools & office
        feh
        gimp
        imagemagick
        libreoffice-fresh
        xournalpp
        musescore
        handbrake
        papers
        abcde
        zbar
        pdfpc
        nautilus
        zoom-us
        filezilla

        # media
        deluge
        vlc
        esphome # To flash devices
        esptool # provides esptool.py

        lm_sensors
        brillo
        xwayland
        xdg-utils
        libnotify
        shotcut
        audacity
        wl-clipboard
        chrysalis
        ;
    };
  };

  gtk = {
    enable = true;
    gtk3.bookmarks = [
      "file:///home/maralorn/2025"
      "file:///home/maralorn/2026"
      "file:///home/maralorn/documents"
      "ftp://athene"
    ];
  };
}
