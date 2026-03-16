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
    gnome = {
      gnome-keyring.enable = true;
      gcr-ssh-agent.enable = false;
      # Maybe one of this can fix ftp in nautilus?
      # evolution-data-server.enable = true;
      # requires `XDG_CURRENT_DESKTOP=GNOME gnome-control-center` to configure.
      # gnome-online-accounts.enable = true;
    };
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
