final: prev: {
  unstable = import prev.flake-inputs.nixos-unstable {
    inherit (prev) system;
  };
  unstableHaskellPackages = final.unstable.haskellPackages;
  nix-output-monitor = prev.flake-inputs'.nix-output-monitor.packages.default;
  #inherit (prev.flake-inputs'.nixos-oldstable.legacyPackages) ddcutil;
  inherit (final.unstable)
    jujutsu
    jjui
    helix
    helix-gpt
    renovate
    heroic
    musescore # Keep, otherwise sometimes I can’t open files.
    ;
}
