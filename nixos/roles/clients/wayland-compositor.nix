{ pkgs, lib, ... }:
{
  environment = {
    systemPackages = [
      pkgs.ddcutil
      pkgs.catppuccin-cursors.latteBlue
    ];
    extraSetup = "rm -r $out/etc/xdg/autostart";
  };
  hardware.i2c.enable = true;
  programs.niri.enable = true;
  services = {
    gnome.gnome-keyring.enable = false;
    keyd = {
      enable = true;
      keyboards.default.settings.main.alt = "overload(alt, macro(leftalt+f))";
    };
    greetd = {
      enable = true;
      vt = 2;
      settings =
        let
          command = "niri-session";
        in
        {
          initial_session = {
            user = "maralorn";
            inherit command;
          };
          default_session.command = "${lib.getExe pkgs.greetd.tuigreet} --time --cmd ${command} --user-menu";
        };
    };
  };
}
