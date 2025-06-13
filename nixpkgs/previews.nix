final: prev: {
  unstable = import prev.flake-inputs.nixos-unstable {
    inherit (prev) system;
  };
  unstableHaskellPackages = final.unstable.haskellPackages;
  nix-output-monitor = prev.flake-inputs'.nix-output-monitor.packages.default;
  inherit (final.unstable) hyprland jujutsu jjui;
}
