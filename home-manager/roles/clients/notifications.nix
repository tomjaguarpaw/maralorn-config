{ config, ... }:
let
  always-visible = {
    default-timeout = 15000;
    invisible = 0;
  };
in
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
      # always-visible exceptions:
      # Criteria have to start with "mode=default" so that they sort *after*
      # "mode=default" in the generated file and thus override its invisible=1
      "mode=default app-name=niri summary=\"Screenshot captured\"" = always-visible;
      "mode=default app-name=kitty summary=\"Claude Code\"" = always-visible;
      "mode=default desktop-entry=org.freedesktop.network-manager-applet" = always-visible;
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
