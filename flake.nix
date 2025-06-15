{
  description = "maralorns configuration";

  inputs = {
    nixos-unstable.url = "nixpkgs/nixos-unstable";
    nixos-stable.url = "nixpkgs/nixos-25.05";
    secrets.url = "git+ssh://forgejo@code.maralorn.de/maralorn/config-secrets";

    ### Specific system features
    home-manager.url = "home-manager/release-25.05";
    nixos-mailserver.url = "git+https://gitlab.com/simple-nixos-mailserver/nixos-mailserver.git?ref=nixos-25.05";
    nixos-hardware.url = "nixos-hardware";
    impermanence.url = "github:nix-community/impermanence";
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixos-stable";
    };

    ### Misc
    # dog-fooding
    nix-output-monitor.url = "git+https://code.maralorn.de/maralorn/nix-output-monitor.git";
    # Workaround for command-not-found being broken with flakes
    nix-index-database = {
      url = "github:Mic92/nix-index-database";
      inputs.nixpkgs.follows = "nixos-stable";
    };

    ### Repo config
    flake-parts.inputs.nixpkgs-lib.follows = "nixos-unstable";
    git-hooks.url = "github:cachix/git-hooks.nix";

  };

  outputs = inputs: inputs.flake-parts.lib.mkFlake { inherit inputs; } (import ./flake-module.nix);
}
