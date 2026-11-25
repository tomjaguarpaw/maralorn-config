{
  lib,
  config,
  pkgs,
  ...
}:
{
  xdg = {
    configFile."mimeapps.list".force = true;
    configFile."inlyne/inlyne.toml".source = (pkgs.formats.toml { }).generate "inlyne.toml" {
      theme = "Light";
      scale = 1.15;
      font-options = {
        regular-font = "Libertinus Serif";
        monospace-font = "Inconsolata";
      };
      light-theme = lib.mapAttrs (_: lib.fromHexString) {
        text-color = "0b1422";
        background-color = "ffffff";
        link-color = "1830c0";
        code-color = "465569";
        quote-block-color = "e8edf3";
        select-color = "9fb4ff";
        checkbox-color = "6f8cff";
      };
    };
    enable = true;
    mime.enable = true;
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
        "text/markdown" = [ "inlyne.desktop" ];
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

      inherit (pkgs)
        dialog-window
        inlyne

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
