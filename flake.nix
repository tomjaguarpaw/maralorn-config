{
  description = "maralorns configuration";

  inputs = {
    nixos-unstable.url = "nixpkgs/nixos-unstable";
    nixos-stable.url = "nixpkgs/nixos-25.05";
    home-manager.url = "home-manager/release-25.05";
    nixos-hardware.url = "nixos-hardware";
    secrets.url = "git+ssh://forgejo@code.maralorn.de/maralorn/config-secrets";

    ### Specific system features
    # Pinning commit to keep compatibility with hyprland 0.49
    hexa-nur-packages = {
      url = "github:mweinelt/nur-packages";
      inputs.nixpkgs.follows = "nixos-stable";
    };
    nixos-mailserver.url = "git+https://gitlab.com/simple-nixos-mailserver/nixos-mailserver.git?ref=nixos-25.05";
    impermanence.url = "github:nix-community/impermanence";
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixos-stable";
    };

    ### Misc
    # The hope is to drop is this once unstable.hyprland and hyprland-plugins advances
    hyprland-plugins.url = "github:hyprwm/hyprland-plugins/a2157f8da740aa7d2909f7e9414f46097d4cd66d";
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
