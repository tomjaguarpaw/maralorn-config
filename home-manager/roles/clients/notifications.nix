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
      "mode=default".invisible = 1;
      "mode=show".invisible = 0;
      anchor = "top-right";
      border-radius = 5;
      font = "B612";
    };
  };
}
