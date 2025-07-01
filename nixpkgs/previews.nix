final: prev: {
  unstable = import prev.flake-inputs.nixos-unstable {
    inherit (final) system;
    inherit (prev) config;
  };
  unstableHaskellPackages = final.unstable.haskellPackages;
  nix-output-monitor = prev.flake-inputs'.nix-output-monitor.packages.default;
  inherit (final.unstable)
    jujutsu
    jjui
    vscode
    vscode-extensions
    ;
  # TODO: Temporary fix until https://github.com/NixOS/nixpkgs/pull/421136 reaches nixos-25.05
  inherit (final.unstable.lixPackageSets.latest) lix;
}
