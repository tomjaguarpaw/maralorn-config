{ config, ... }:
{
  status-script.env = [ config.services.mako.package ];
  services.mako = {
    enable = true;
    settings = {
      anchor = "top-right";
      # Catppuccin Latte, same literals as eww-config/eww.scss's $background,
      # $accent and $foreground.
      background-color = "#eff1f5";
      border-color = "#1e66f5";
      border-radius = 5;
      # mako's background is the same hex as kitty's, so without a border a
      # popup over a terminal has no visible edge at all.
      border-size = 2;
      font = "B612";
      text-color = "#4c4f69";
      "mode=default".invisible = 1;
      # Two exceptions, frequent enough to be noise if they pile up. Both
      # criteria have to start with "mode=default" so that they sort *after*
      # "mode=default" in the generated file and thus override its invisible=1
      # -- mako applies criteria in file order, last match wins, and the
      # home-manager module emits sections in attribute-name order.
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
      "mode=show".invisible = 0;
      # mako is urgency-blind by default; eww-config/eww.scss's $alert is this
      # repo's urgent colour.
      "urgency=critical" = {
        background-color = "#82184f";
        border-color = "#82184f";
        text-color = "#eff1f5";
      };
    };
  };
}
