{
  inputs,
  withSystem,
  lib,
  ...
}:
{
  imports = [
    inputs.git-hooks.flakeModule
    ./nixos/flake-module.nix
    ./packages/flake-module.nix
    ./nixpkgs/flake-module.nix
    ./dns/flake-module.nix
  ];
  systems = [ "x86_64-linux" ];
  flake = {
    mylib = {
      # Derives a safe StartLimitIntervalSec (seconds) from RestartSec (seconds)
      # so a crash-looping unit actually hits the start limit instead of
      # restarting forever. The (burst + 1) factor leaves margin over the bare
      # minimum; with exponential backoff pass RestartMaxDelaySec as restartSec.
      # Defaults: RestartSec=100ms (systemd.service(5)); StartLimitBurst=5,
      # StartLimitIntervalSec=10s (systemd-system.conf(5)).
      startLimitIntervalSec =
        {
          restartSec,
          burst ? 5,
        }:
        burst * (restartSec + lib.min 2 restartSec);
      flattenAttrs =
        attrs:
        lib.listToAttrs (
          lib.flatten (
            lib.mapAttrsToList (
              outer_key:
              lib.mapAttrsToList (
                inner_key: value: {
                  name = "${outer_key}-${inner_key}";
                  inherit value;
                }
              )
            ) attrs
          )
        );
      nixFromDirs =
        let
          nixFromDir =
            dir:
            builtins.concatLists (
              builtins.attrValues (
                builtins.mapAttrs (
                  name: path_type:
                  if path_type == "regular" && builtins.match "[^_].*\\.nix" name != null then
                    [ (import (dir + "/${name}")) ]
                  else if path_type == "directory" then
                    nixFromDir (dir + "/${name}")
                  else
                    [ ]
                ) (builtins.readDir dir)
              )
            );
        in
        builtins.concatMap nixFromDir;
    };
    iso = withSystem "x86_64-linux" (
      { pkgs, ... }:
      (pkgs.nixos {
        imports = [
          ./iso.nix
          "${inputs.nixos-stable}/nixos/modules/installer/cd-dvd/installation-cd-graphical-calamares-gnome.nix"
        ];
      }).config.system.build.isoImage
    );
  };

  perSystem =
    {
      inputs',
      lib,
      config,
      pkgs,
      ...
    }:
    {
      devShells.default = pkgs.mkShell {
        packages = config.pre-commit.settings.enabledPackages;
        inherit (config.pre-commit) shellHook;
      };

      pre-commit =
        let
          generated_nix_files = [
            "packages/.*/default\\.nix"
            "hardware-configuration\\.nix"
          ];
        in
        {
          pkgs = inputs'.nixos-unstable.legacyPackages;
          check.enable = true;
          settings = {
            default_stages = [ "pre-push" ];
            tools = {
              fourmolu = lib.mkForce (lib.getBin pkgs.unstableHaskellPackages.fourmolu);
              cabal-gild = lib.mkForce (lib.getBin pkgs.unstableHaskellPackages.cabal-gild);
            };
            excludes = [ "\\.zsh$" ] ++ generated_nix_files;
            hooks = {
              hlint.enable = true;
              nixfmt.enable = true;
              cabal2nix.enable = true;
              nil.enable = true;
              deadnix.enable = true;
              statix = {
                enable = true;
                settings.ignore = generated_nix_files;
              };
              fourmolu.enable = true;
              ormolu.settings.defaultExtensions = [
                "TypeApplications"
                "BangPatterns"
                "ImportQualifiedPost"
                "BlockArguments"
              ];
              shellcheck.enable = true;
              cabal-gild.enable = true;
              typos = {
                enable = true;
                excludes = [ "^packages/bluefin-reflex/vendor/" ];
              };
              prettier = {
                enable = true;
                files = "\\.(scss|ya?ml|md|json|graphql|js)$";
                excludes = [
                  "^packages/nixpkgs-bot/vendor/"
                  "^packages/bluefin-reflex/vendor/"
                  "^keyboard-layout\\.json$"
                  "^stylus\\.json$"
                ];
              };
              actionlint = {
                enable = true;
                files = "^\\.forgejo/workflows/";
                args = [
                  "-config-file"
                  ".forgejo/actionlint.yaml"
                ];
              };
              ripsecrets.enable = true;
              check-merge-conflicts.enable = true;
              check-added-large-files = {
                enable = true;
                args = [ "--enforce-all" ];
                excludes = [ "^packages/nixpkgs-bot/vendor/github-schema\\.graphql$" ];
              };
              end-of-file-fixer.enable = true;
              trim-trailing-whitespace.enable = true;
              stylua = {
                enable = true;
                excludes = [ "^home-manager/roles/clients/autosave\\.lua$" ];
              };
              typstyle.enable = true;
            };
          };
        };
    };
}
