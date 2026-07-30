{ lib, inputs, ... }:
{
  perSystem =
    { inputs', system, ... }:
    {
      _module.args.pkgs = import inputs.nixos-stable {
        inherit system;
        config = {
          allowUnfreePredicate =
            pkg:
            builtins.elem (lib.getName pkg) [
              "zoom"
              "discord"
              "steam"
              "steam-run"
              "steam-original"
              "steam-unwrapped"
              "factorio-space-age"
              "teamviewer"
              "outline"
              "vscode"
              "vscode-extension-github-copilot"
              "vscode-extension-github-copilot-chat"
              "vscode-extension-visualjj-visualjj"
              "copilot-language-server"
              "github-copilot-cli"
              "minecraft-server"
              "claude-code"
              # SSPL. athene’s CPU has no AVX, so no official mongodb ≥5.0
              # binary runs there; nixpkgs builds it from source with
              # mozjs-noavx.patch instead. See nixos/roles/athene/habitica.nix.
              "mongodb"
            ];
          permittedInsecurePackages = [ "olm-3.2.16" ];
        };
        overlays = [
          (_: _: {
            flake-inputs = inputs;
            flake-inputs' = inputs';
          })
        ]
        ++ (
          let
            overlayPath = ./.;
            candidates = lib.attrNames (builtins.readDir overlayPath);
            pathToOverlay = n: overlayPath + ("/" + n);
            isNixFile = n: builtins.match ".*\\.nix" n != null;
            isNixDir = n: builtins.pathExists (pathToOverlay n + "/default.nix");
            notDefault = n: n != "flake-module.nix";
            isOverlay = n: (isNixDir n || isNixFile n) && notDefault n;
            overlays = builtins.filter isOverlay candidates;
            importOverlay = n: import (pathToOverlay n);
          in
          map importOverlay overlays
        );
      };
    };
}
