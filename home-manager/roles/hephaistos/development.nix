{ pkgs, ... }:
let
  language-config = {
    language = [
      {
        name = "haskell";
        formatter = {
          command = "ormolu";
          args = [
            "--stdin-input-file"
            "/home/maralorn/git/connect/common/src/Common/Api.hs"
          ];
        };
      }
      {
        name = "haskell";
        auto-format = true;
      }
    ];
  };
  jj-config = {
    fix.tools = {
      hlint = {
        command = [
          "hlint"
          "-"
          "--refactor"
        ];
        patterns = [
          "glob:**/*.hs"
        ];
      };
      ormolu = {
        command = [
          "ormolu"
          "--stdin-input-file"
          "$path"
        ];
        patterns = [
          "glob:**/*.hs"
        ];
      };
    };
  };
  toToml = (pkgs.formats.toml { }).generate;
in
{
  status-script.env = [
    pkgs.klog-time-tracker
  ];
  home.packages = [
    # TODO: Does not work because it is impure
    #(import (pkgs.fetchFromGitHub {
    #  owner = "maralorn";
    #  repo = "obelisk";
    #  rev = "efb181b5294bd9c0bf06f6b9b5903ebdaee823d0";
    #  sha256 = "sha256-hOSKhJVL/OHxwUO6KqPUMb8llKEz+R/pipzmwg730QE=";
    #}) { system = "x86_64-linux"; }).command
    pkgs.awscli2
    pkgs.klog-time-tracker
    (pkgs.writeShellScriptBin "unpack" ''
      ob --no-handoff thunk unpack "$1"
      cd "$1"
      git config user.name "Malte Ott"
      git config user.email "mott@heilmannsoftware.de"
    '')
    (pkgs.writeShellScriptBin "pack" ''
      ob --no-handoff thunk pack "$1"
    '')
    pkgs.remmina
    pkgs.mdbtools
    (pkgs.writeShellScriptBin "configure-connect-repo" ''
      set -e
      git config user.name "Malte Ott"
      git config user.email "mott@heilmannsoftware.de"
      mkdir -p .helix
      mkdir -p .jj/repo
      nom build ${(toToml "languages.toml" language-config).outPath} -o .helix/languages.toml
      echo "Overriding .jj/repo/config.toml, which currently is:"
      cat .jj/repo/config.toml || echo "(does not exist)"
      rm .jj/repo/config.toml
      nom build ${(toToml "config.toml" jj-config).outPath} -o .jj/repo/config.toml
      echo "use nix" > .envrc
      direnv allow
    '')
  ];
}
