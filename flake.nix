{
  description = "maralorns configuration";

  inputs = {
    nixos-unstable.url = "nixpkgs/nixos-unstable";
    nixos-stable.url = "nixpkgs/nixos-26.05";
    secrets.url = "git+ssh://forgejo@code.maralorn.de/maralorn/config-secrets";

    ### Specific system features
    home-manager.url = "home-manager/release-26.05";
    nixos-mailserver.url = "git+https://gitlab.com/simple-nixos-mailserver/nixos-mailserver.git?ref=nixos-26.05";
    nixos-hardware.url = "nixos-hardware";
    impermanence.url = "github:nix-community/impermanence";
    disko = {
      url = "github:nix-community/disko";
      inputs.nixpkgs.follows = "nixos-stable";
    };

    ### Misc
    # dog-fooding
    nix-output-monitor.url = "git+https://code.maralorn.de/maralorn/nix-output-monitor.git";
    gitea-mq.url = "github:Mic92/gitea-mq";
    codebase-memory-mcp = {
      url = "github:DeusData/codebase-memory-mcp";
      inputs.nixpkgs.follows = "nixos-stable";
    };
    # Not in nixpkgs. No nixpkgs follows: upstream pins the hash of bun's baseline (non-AVX2)
    # build to its own nixpkgs' bun version.
    backlog-md.url = "github:MrLesk/Backlog.md";

    ### Repo config
    flake-parts.inputs.nixpkgs-lib.follows = "nixos-unstable";
    git-hooks.url = "github:cachix/git-hooks.nix";

  };

  outputs = inputs: inputs.flake-parts.lib.mkFlake { inherit inputs; } (import ./flake-module.nix);
}
