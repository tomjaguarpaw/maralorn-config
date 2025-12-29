{ pkgs, lib, ... }:
{
  home.packages = builtins.attrValues {
    inherit (pkgs) jjui jj-pre-push;
    jpr = pkgs.writeShellScriptBin "jpr" ''
      set -ex -o pipefail
      shopt -s extglob
      if [[ "$1" == "" ]]; then
        rev="@"
      else
        rev="$1"
      fi

      desc="$(jj log -T 'self.description()' -r "$rev" --no-graph | head -n1)"

      if [[ "$desc" == "" ]]; then
        jj desc -r "$rev"
        desc="$(jj log -T 'self.description()' -r "$rev" --no-graph | head -n1)"
      fi

      branch=$(jj log -T 'self.bookmarks()' -r "$rev" --no-graph | sd "\*" "")

      if [[ "$branch" == "" ]]; then
        branch=$(echo "''${desc//+([^[:alnum:]])/-}" | tr '[:upper:]' '[:lower:]')
        jj bookmark set "$branch" -r "$rev" --quiet
      fi

      jj bookmark track "$branch@origin"
      jj-pre-push push -r "$rev"

      if gh repo view 2> /dev/null > /dev/null; then
        reviewer=""
        if [[ "$(gh repo view --json owner --jq .owner.login)" == "heilmannsoftware" ]]; then
          read -p "Review by: default: tobi, any input: slobi> " other
          if [[ "$other" == "" ]]; then
            reviewer="--reviewer TobiasPleyer"
          else
            reviewer="--reviewer bidigo"
          fi
        fi
        gh pr create $reviewer --head "$branch" --title "$desc" --fill
      else
        tea pr create --assignees marabot --head "$branch" --title "$desc"
      fi

      if [[ "$rev" == "@" ]]; then
        jj new
      fi
    '';
  };
  xdg.configFile."jjui/config.toml".source = (pkgs.formats.toml { }).generate "config.toml" {
    preview = {
      show_at_bottom = true;
      show_at_start = true;
    };
    ui = {
      auto_refresh_interval = 5;
      tracer.enabled = true;
    };
    graph.batch_size = 80; # My monitor is really big.
    custom_commands = {
      "jj push" = {
        key_sequence = [
          ","
          "p"
          "a"
        ];
        args = [ "push" ];
      };
      "jj push selected bookmark(s)" = {
        key_sequence = [
          ","
          "p"
          "b"
        ];
        args = [
          "push"
          "-r"
          "$change_id"
        ];
      };
      "pull request" = {
        desc = "pull request";
        key_sequence = [
          ","
          "p"
          "r"
        ];
        args = [
          "pr"
          "$change_id"
        ];
        show = "interactive";
      };
      "resolve with mergiraf" = {
        desc = "resolve with mergiraf";
        key_sequence = [
          ","
          "m"
        ];
        args = [
          "resolve"
          "-r"
          "$change_id"
          "--tool"
          "mergiraf"
        ];
      };
      "resolve with meld" = {
        key_sequence = [
          ","
          "r"
        ];
        desc = "resolve with meld";
        args = [
          "resolve"
          "-r"
          "$change_id"
        ];
      };
      "simplify parents" = {
        key_sequence = [
          ","
          "s"
        ];
        desc = "simplify parents";
        args = [
          "simplify-parents"
          "-r"
          "$change_id"
        ];
      };
      "fix" = {
        key_sequence = [
          ","
          "f"
        ];
        desc = "fix";
        args = [
          "fix"
          "-s"
          "$change_id"
        ];
      };
    };
  };
  programs = {
    jujutsu = {
      enable = true;
      settings = {
        user = {
          name = "maralorn";
          email = "mail@maralorn.de";
        };
        aliases = {
          pr = [
            "util"
            "exec"
            "--"
            "jpr"
          ];
          push = [
            "util"
            "exec"
            "--"
            "jj-pre-push"
            "push"
          ];
        };
        ui = {
          default-command = "log"; # suppresses warning
          #show-cryptographic-signatures = true;
        };
        git.private_commits = "description(glob:'local:*')";
        revsets.log = "present(@) | ancestors(immutable_heads().., 2) | trackedtrunks()";
        snapshot.auto-update-stale = true;
        templates = {
          log = "builtin_log_oneline";

          draft_commit_description = ''
            concat(
              builtin_draft_commit_description,
              "\nJJ: ignore-rest\n",
              diff.git(),
            )
          '';
        };
        revset-aliases =
          let
            trunkcandidates = [
              "main"
              "master"
              "develop"
              "beta"
              "converts"
              "haskell-updates"
              "staging"
            ];
          in
          {
            "closure(x)" = "fork_point(x)::x";
            "trunks()" = lib.concatStringsSep " | " (
              [
                "remote_bookmarks(glob:\"release-*\")"
                "remote_bookmarks(glob:\"staging-*\")"
              ]
              ++ map (x: "present(${x}@origin)") trunkcandidates
            );
            "trackedtrunks()" = lib.concatStringsSep " | " (
              [
                "bookmarks(glob:\"release-*\")"
                "bookmarks(glob:\"staging-*\")"
              ]
              ++ map (x: "present(${x})") trunkcandidates
            );
            "immutable_heads()" = "builtin_immutable_heads() | trunks()";
          };
        template-aliases = {
          "format_short_id(id)" = "id.shortest()";
          "format_timestamp(timestamp)" = "timestamp.ago()";
        };
      };
    };
    git = {
      enable = true;
      ignores = [
        ".direnv"
        ".syncthing*.tmp"
        ".helix"
        ".zsh_config"
        "*.swp"
        "*.autosave~"
        "*.aux"
        "*.bbl"
        "*.fls"
        "*.idx"
        "*.ilg"
        "*.ind"
        "*.log"
        "*.out"
        "*.toc"
        "*.bcf"
        "*.blg"
        "*.fdb*"
        "*.thm"
        "*.run.xml"
        "*.slnc"
        "*.glade~"
        "__pycache__"
        ".hledger-web_client_session_key.aes"
        ".nix-gc-roots"
        "result"
      ];
      settings = {
        alias = {
          sync = "!git pull -r && git push";
          cpr = "!f() { git fetch origin refs/pull/$1/head && git checkout FETCH_HEAD; }; f";
        };

        merge.conflictStyle = "diff3";
        pull.ff = "only";
        core.editor = "hx";
        init.defaultBranch = "main";
        push.autoSetupRemote = true;
        user = {
          email = "mail@maralorn.de";
          name = "maralorn";
        };
      };
    };
  };
}
