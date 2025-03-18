final: prev: {
  unstable = import prev.flake-inputs.nixos-unstable {
    inherit (prev) system;
    #  config.allowUnfreePredicate = pkg: builtins.elem (prev.lib.getName pkg) [ "factorio-space-age" ];
  };
  unstableHaskellPackages = final.unstable.haskellPackages;
  nix-output-monitor = prev.flake-inputs'.nix-output-monitor.packages.default;
  #inherit (prev.flake-inputs'.nixos-oldstable.legacyPackages) ddcutil;
  inherit (final.unstable)
    jujutsu
    lazyjj
    gg-jj
    jjui
    helix
    helix-gpt
    ;
}
