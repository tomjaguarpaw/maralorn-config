final: prev: {
  unstable = import prev.flake-inputs.nixos-unstable {
    inherit (final.stdenv.hostPlatform) system;
    inherit (prev) config;
  };
  unstableHaskellPackages = final.unstable.haskellPackages;
  nix-output-monitor = prev.flake-inputs'.nix-output-monitor.packages.default;
  codebase-memory-mcp = prev.flake-inputs'.codebase-memory-mcp.packages.default;
  backlog-md = prev.flake-inputs'.backlog-md.packages.default;
  inherit (final.unstable)
    github-copilot-cli
    copilot-language-server
    claude-code
    ;
  lix = final.lixPackageSets.latest.lix; # Bumped to 2.95 because 2.94 throws when checking out obelisk.
}
