{ pkgs, lib, ... }:
let
  jj-config = {
    user = {
      name = "Malte Ott";
      email = "mott@heilmannsoftware.de";
    };
    template-aliases."format_short_signature(signature)" = "signature.email().local()";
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
  toJson = (pkgs.formats.json { }).generate;
  hls-settings = {
    haskell = {
      formattingProvider = "ormolu";
      plugin = {
        ormolu.config.external = true;
        semanticTokens.globalOn = true;
      };
      sessionLoading = "multipleComponents";
    };
  };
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
    pkgs.haskellPackages.nix-thunk
    pkgs.klog-time-tracker
    (pkgs.writeShellScriptBin "unpack" ''
      set -ex
      ${lib.getExe pkgs.haskellPackages.nix-thunk} unpack "$1"
      cd "$1"
      configure-hs-repo
      BRANCH=$(git symbolic-ref --short HEAD)
      jj bookmark track master --remote=origin
      if [[ "$BRANCH" != "master" ]]; then
        jj bookmark track "$BRANCH" --remote=origin
      fi
    '')
    (pkgs.writeShellScriptBin "pack" ''
      set -ex
      pushd "$1"
      # Push all tracked bookmarks (fast-forward only); the sync check below is the gate.
      jj git push --tracked || true
      # Abort unless every local bookmark is in sync with its origin counterpart.
      # A local bookmark is in sync iff origin tracks it with zero ahead/behind;
      # anything missing from that set (never pushed, ahead, or behind) is unsynced.
      UNSYNCED=$(comm -23 \
        <(jj bookmark list -T 'if(remote, "", name ++ "\n")' | sort -u) \
        <(jj bookmark list --all-remotes -T 'if(remote == "origin" && tracked && tracking_ahead_count.zero() && tracking_behind_count.zero(), name ++ "\n", "")' | sort -u))
      if [[ -n "$UNSYNCED" ]]; then
        echo "Some bookmarks are not in sync with origin; aborting:" >&2
        echo "$UNSYNCED" >&2
        exit 1
      fi
      # With more than one bookmark, drop master so the thunk records the feature branch.
      if [[ $(jj bookmark list -T 'if(remote, "", name ++ "\n")' | wc -l) -gt 1 ]]; then
        jj bookmark forget master
      fi
      # Exactly one bookmark must remain to pack.
      if [[ $(jj bookmark list -T 'if(remote, "", name ++ "\n")' | wc -l) != "1" ]]; then
        exit 1
      fi
      BM=$(jj bookmark list -T 'if(remote, "", name ++ "\n")')
      jj new "$BM"
      git checkout "$BM"
      git branch --set-upstream-to=origin/"$BM" "$BM"
      git pull
      popd
      rm -rf "$1/.jj" "$1/hls.json"
      ${lib.getExe pkgs.haskellPackages.nix-thunk} pack "$1"
    '')
    pkgs.remmina
    pkgs.mdbtools
    (pkgs.writeShellScriptBin "configure-hs-repo" ''
      set -ex
      git config user.name "Malte Ott"
      git config user.email "mott@heilmannsoftware.de"
      if [ ! -d .jj ]; then jj git init --colocate .; fi
      mkdir -p .jj/repo
      nix build ${(toJson "hls.json" hls-settings).outPath} -o hls.json
      rm -f ~/.config/jj/repos/$(cat .jj/repo/config-id)/config.toml
      nix build ${(toToml "config.toml" jj-config).outPath} -o ~/.config/jj/repos/$(cat .jj/repo/config-id)/config.toml
    '')
  ];
}
