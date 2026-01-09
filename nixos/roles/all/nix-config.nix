{
  pkgs,
  config,
  lib,
  ...
}:
{
  nix = {
    # Extra Option which is on by default: allow-import-from-derivation = true
    package = pkgs.lix;
    settings = {
      trusted-public-keys = [
        "cache.maralorn.de:nul5zddJUyqgWvtcailq5WMdnqWXMmSY/JOxumIvTdU="
        "ryantrinkle.com-1:JJiAKaRv9mWgpVAz8dwewnZe0AzzEAzPkagE9SP5NWI="
        "nixcache.heilmannsoftware.net:5kPz/A5gVCs8E96y8PlT10sdAJtAQ5n4n3E0j7UXGQA="
        "hephaistos-1:/DZRwvt5b4P5n/lnzBX2vJdGoqqRYVzu7MVpSyNS8W0="
        "zeus-1:F916+XzMZ/YNNpjOA6mE02GlveXngGwv3EvdldGZRTk="
      ];
      trusted-substituters = [
        "https://nixcache.reflex-frp.org"
        "http://nixcache.heilmannsoftware.net"
        "https://cache.maralorn.de"
      ];
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      connect-timeout = 2;
      # deprecated-features = [
      #   "url-literals"
      # ];
      fallback = true;
      auto-optimise-store = true;
      builders-use-substitutes = true;
      keep-derivations = true;
      keep-outputs = true;
      warn-dirty = false;
    };

    registry = {
      nixpkgs-unstable = {
        from = {
          type = "indirect";
          id = "nixpkgs-unstable";
        };
        flake = pkgs.flake-inputs.nixos-unstable;
      };
    };
    optimise.automatic = lib.mkDefault true;
    distributedBuilds = lib.mkDefault true;
    gc = {
      automatic = lib.mkDefault true;
      options = lib.mkDefault "--delete-older-than 30d";
      persistent = true;
      dates = "Friday 03:00";
      randomizedDelaySec = "2h";
    };
  };

  programs.ssh.knownHosts = {
    "build1.darmstadt.ccc.de".publicKey =
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIE/oyJPRwW3bJoWKtXSrVOiqMaKq+9yd03+N2PuCbMKv";
    "build2.darmstadt.ccc.de".publicKey =
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOZ7/eZLTfUD7Ejjio+8ivNFb8iyK1CD5Pq8uCDojT+z";
    "build3.darmstadt.ccc.de".publicKey =
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIM2D/SwJf46XCoim06lOyO42JqJiTeM8UMkT4bYluJJr";
    "build4.darmstadt.ccc.de".publicKey =
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDu9ZsbUYaCzzZv4vn22KrKi/R9pCfOEe4aYWyLd96C1";
  };

  environment.etc."nix/machines".source = toString (
    pkgs.runCommand "nix-machines" { } ''
      cp $(${lib.getExe pkgs.builders-configurator} ${config.networking.hostName} --without-connection) $out
    ''
  );

  systemd.services = {
    nix-gc.serviceConfig.Type = "oneshot";
    nix-optimise.serviceConfig.Type = "oneshot";
  };
}
