{ pkgs, ... }:
{

  environment.systemPackages = [
    #pkgs.helix
    pkgs.fd
    pkgs.htop
    pkgs.tree
    pkgs.lazygit
  ];

  nix.settings.experimental-features = [
    "nix-command"
    "flakes"
  ];

  console = {
    earlySetup = true;
    keyMap = "neo";
  };
}
