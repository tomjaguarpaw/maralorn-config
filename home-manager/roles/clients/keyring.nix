{ pkgs, ... }:
{
  services.gnome-keyring = {
    enable = true;
    components = [ "secrets" ];
  };
  home.packages = builtins.attrValues {
    inherit (pkgs) seahorse;
  };
}
