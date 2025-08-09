{ pkgs, config, ... }:
let
  wallpaper = pkgs.fetchurl {
    url = "https://images-assets.nasa.gov/image/PIA12832/PIA12832~orig.jpg";
    hash = "sha256-3yhQlzspkpJL5aoeC7kuiJ5I5SJqv2eixwxI8PQMeVU=";
  };
in
{
  programs.swaylock = {
    enable = true;
    package = pkgs.swaylock-effects;
    settings = {
      image = wallpaper;
      indicator-caps-lock = true;
      hide-keyboard-layout = true;
      indicator = true;
      clock = true;
      datestr = "${config.myOptions.hostName}";
      scaling = "fill";
    };
  };
}
