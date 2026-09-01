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
      # A readout plate, using eww-config/eww.scss's $readout, $ink and $accent.
      background-color = "#e8ecfd";
      text-color = "#111a52";
      border-color = "#3344ff";
      # .component in eww.scss carries an accent rail down its left edge; mako
      # has no per-side border, so its asymmetric corners stand in for one.
      border-radius = "1,7,7,1";
      # mako's background is near enough to kitty's that without a border a
      # popup over a terminal has no visible edge at all.
      border-size = 2;
      icon-border-radius = 3;
      padding = "6,10";
      margin = 8;
      progress-color = "over #3344ff40";
      font = "B612";
      # letter_spacing is in 1024ths of a point, so 600 is the ~0.6pt tracking
      # that eww.scss's .chassis-header uses to mark a heading.
      format = "<span letter_spacing='600' weight='bold'>%s</span>\\n%b";
      "mode=default".invisible = 1;
      # always-visible exceptions:
      # Criteria have to start with "mode=default" so that they sort *after*
      # "mode=default" in the generated file and thus override its invisible=1
      "mode=default app-name=niri summary=\"Screenshot captured\"" = always-visible;
      "mode=default app-name=kitty summary=\"Claude Code\"" = always-visible;
      "mode=default desktop-entry=org.freedesktop.network-manager-applet" = always-visible;
      "mode=show".invisible = 0;
      # mako is urgency-blind by default. The plate stays light so the body text
      # keeps its contrast; eww.scss's $alert marks it instead.
      "urgency=critical" = {
        background-color = "#ffe9ee";
        border-color = "#ff5577";
        border-size = 3;
        text-color = "#5c0a22";
      };
    };
  };
}
