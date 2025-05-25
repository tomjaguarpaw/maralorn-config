{ pkgs, lib, ... }:
{
  environment = {
    systemPackages = [
      pkgs.ddcutil
      (pkgs.writeShellScriptBin "launch-wayland" "exec Hyprland |& ts '[%Y-%m-%d %H:%M:%S]' >> /run/user/$UID/hyprland.log")
    ];
    extraSetup = "rm -r $out/etc/xdg/autostart";
  };
  hardware.i2c.enable = true;
  programs = {
    hyprland.enable = true;
    niri.enable = true;
  };
  services.greetd = {
    enable = true;
    vt = 2;
    settings =
      let
        command = "launch-wayland";
      in
      {
        initial_session = {
          user = "maralorn";
          inherit command;
        };
        default_session.command = "${lib.getExe pkgs.greetd.tuigreet} --time --cmd ${command} --user-menu";
      };
  };
}
