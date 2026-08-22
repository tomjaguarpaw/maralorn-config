{ config, ... }:
{
  status-script.env = [ config.services.mako.package ];
  services.mako = {
    enable = true;
    settings = {
      # Catppuccin Latte, same literals as eww-config/eww.scss and fuzzel.nix.
      # mako's background is the same hex as kitty's, so without a border a
      # popup over a terminal has no visible edge at all.
      background-color = "#eff1f5";
      border-color = "#1e66f5";
      border-size = 2;
      text-color = "#4c4f69";
      # mako is urgency-blind by default; $alert is this repo's urgent colour.
      "urgency=critical" = {
        background-color = "#82184f";
        border-color = "#82184f";
        text-color = "#eff1f5";
      };
      # Notifications are only drawn while the eww overlay is open: the overlay
      # toggle in niri.nix adds/removes the "show" mode.
      "mode=default".invisible = 1;
      "mode=show".invisible = 0;
      # Two exceptions, which are frequent enough to be noise if they pile up:
      # they pop up right away and expire on their own. Both criteria have to
      # start with "mode=default" so that they sort *after* "mode=default" in
      # the generated file and thus override its invisible=1 -- mako applies
      # criteria in file order, last match wins, and the home-manager module
      # emits sections in attribute-name order.
      # Claude Code arrives via kitty's OSC-99, so app-name is plain "kitty"
      # for every OSC-99 sender; only the summary identifies it.
      "mode=default app-name=kitty summary=\"Claude Code\"" = {
        default-timeout = 15000;
        invisible = 0;
      };
      # Matched on desktop-entry because nm-applet's app-name is translated.
      "mode=default desktop-entry=org.freedesktop.network-manager-applet" = {
        default-timeout = 15000;
        invisible = 0;
      };
      anchor = "top-right";
      border-radius = 5;
      font = "B612";
    };
  };
}
