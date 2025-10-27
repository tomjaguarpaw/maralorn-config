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
    esptool # insecure on stable
    esphome # insecure on stable
    ;
}
