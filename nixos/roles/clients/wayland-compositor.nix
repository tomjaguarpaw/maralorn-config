{ pkgs, lib, ... }:
{
  environment = {
    systemPackages = [
      pkgs.ddcutil
      pkgs.catppuccin-cursors.latteBlue
      pkgs.keyd
    ];
    extraSetup = "rm -r $out/etc/xdg/autostart";
  };
  hardware.i2c.enable = true;
  programs.niri.enable = true;
  services = {
    gnome.gnome-keyring.enable = false;
    keyd = {
      enable = true;
      keyboards.default.settings.main = {
        alt = "overload(alt, macro(leftalt+/))";
        rightalt = "102nd";
      };
    };
    greetd = {
      enable = true;
      settings =
        let
          command = "niri-session";
        in
        {
          initial_session = {
            user = "maralorn";
            inherit command;
          };
          default_session.command = "${lib.getExe pkgs.tuigreet} --time --cmd ${command} --user-menu";
        };
    };
  };
}
