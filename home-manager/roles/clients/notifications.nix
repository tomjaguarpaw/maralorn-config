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
      # The eww overlay is a layer-shell surface on the overlay layer, so mako's
      # default `top` puts notifications behind its dark backdrop. Within one
      # layer the surface mapped last wins, and niri.nix's toggle-overlay opens
      # eww before it runs `makoctl mode -a show`.
      layer = "overlay";
      # The frost slate and holo edge from eww-config/eww.scss.
      background-color = "#dce5ff";
      text-color = "#0b1422";
      border-color = "#94a9ff";
      # mako's background is near enough to kitty's that without a border a
      # popup over a terminal has no visible edge at all.
      border-size = 2;
      padding = "6,12";
      margin = 8;
      progress-color = "over #2040ff40";
      font = "Saira";
      # letter_spacing is in 1024ths of a point: 1536 is the 2px tracking (at 96 dpi) of
      # eww.scss's small-caps .band.
      format = "<span font_family='Oxanium' letter_spacing='1536' weight='bold' font_variant='small-caps'>%s</span>\\n%b";
      "mode=default".invisible = 1;
      # always-visible exceptions:
      # Criteria have to start with "mode=default" so that they sort *after*
      # "mode=default" in the generated file and thus override its invisible=1
      "mode=default app-name=niri summary=\"Screenshot captured\"" = always-visible;
      "mode=default app-name=kitty summary=\"Claude Code\"" = always-visible;
      "mode=default desktop-entry=org.freedesktop.network-manager-applet" = always-visible;
      "mode=show".invisible = 0;
      # mako is urgency-blind by default. eww.scss's $alert marks critical popups. The critical
      # section only changes the border, so the frost plate and ink text keep their contrast.
      "urgency=critical" = {
        border-color = "#ff5577";
        border-size = 3;
      };
    };
  };
}
