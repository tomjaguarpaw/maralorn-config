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
    # Not in nixpkgs. No nixpkgs follows: upstream pins the hash of bun's baseline (non-AVX2)
    # build to its own nixpkgs' bun version.
    # Pinned to 1.53.0: 1.55.2's bun2nix build skips patches/gray-matter@4.0.3.patch, so gray-matter calls js-yaml 4's removed safeLoad.
    backlog-md.url = "github:MrLesk/Backlog.md/419ea1e6511cd2ff81799db75d2ee3b07cecd477";

    ### Repo config
    flake-parts.inputs.nixpkgs-lib.follows = "nixos-unstable";
    git-hooks.url = "github:cachix/git-hooks.nix";

  };

  outputs = inputs: inputs.flake-parts.lib.mkFlake { inherit inputs; } (import ./flake-module.nix);
}
