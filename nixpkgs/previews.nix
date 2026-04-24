final: prev: {
  unstable = import prev.flake-inputs.nixos-unstable {
    inherit (final.stdenv.hostPlatform) system;
    inherit (prev) config;
  };
  unstableHaskellPackages = final.unstable.haskellPackages;
  nix-output-monitor = prev.flake-inputs'.nix-output-monitor.packages.default;
  inherit (final.unstable)
    jujutsu
    jjui
    vscode
    vscode-extensions
    github-copilot-cli
    copilot-language-server
    claude-code
    ;
}
