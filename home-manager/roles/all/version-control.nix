{
  pkgs,
  lib,
  config,
  ...
}:
{
  home.packages = builtins.attrValues {
    inherit (pkgs)
      jjui
      jj-pre-push
      wlr-which-key
      ;
    jpr = pkgs.writeShellScriptBin "jpr" ''
      set -ex -o pipefail
      shopt -s extglob
      if [[ "$1" == "" ]]; then
        rev="@"
      else
        rev="$1"
      fi
      base="$(jj log -n 1 -r "(ancestors($rev) & remote_bookmarks()) ~ $rev" --no-graph -T local_bookmarks | awk '{print $1}')"

      desc="$(jj log -T 'self.description()' -r "$rev" --no-graph | head -n1)"

      if [[ "$desc" == "" ]]; then
        jj desc -r "$rev"
        desc="$(jj log -T 'self.description()' -r "$rev" --no-graph | head -n1)"
      fi

      is_heilmannsoftware=$(gh repo view 2> /dev/null > /dev/null && [[ "$(gh repo view --json owner --jq .owner.login)" == "heilmannsoftware" ]] && echo true || echo false)

      has_forgejo_remote=$(git remote -v | grep -q 'code\.maralorn\.de' && echo true || echo false)

      remote="origin"
      maralorn_remote=$(git remote -v | grep 'github\.com[:/]maralorn/' | head -n1 | awk '{print $1}' || true)
      if [[ "$maralorn_remote" != "" && "$maralorn_remote" != "origin" ]]; then
        remote="$maralorn_remote"
      fi

      branch=$(jj log -T 'self.bookmarks()' -r "$rev" --no-graph | sd "\*" "")

      if [[ "$branch" == "" ]]; then
        branch=$(echo "''${desc//+([^[:alnum:]])/-}" | tr '[:upper:]' '[:lower:]')
        if [[ "$is_heilmannsoftware" == "true" ]]; then
          branch="mott/$branch"
        else
          branch="maralorn/$branch"
        fi
        jj bookmark set "$branch" -r "$rev" --quiet
      fi

      jj bookmark track "$branch" --remote="$remote"
      jj-pre-push push -r "$rev" --remote "$remote"

      if [[ "$has_forgejo_remote" == "true" ]]; then
        tea pr create --assignees marabot --head "$branch" --title "$desc"
      elif gh repo view 2> /dev/null > /dev/null; then
        reviewer=""
        draft=""
        if [[ "$is_heilmannsoftware" == "true" ]]; then
          export CHOICE_FILE=$(mktemp)
          ${lib.getExe pkgs.wlr-which-key} ${
            pkgs.writeText "jpr-menu.json" (
              builtins.toJSON {
                font = "B612 Mono 16";
                color = "#4c4f69";
                background = "#eff1f5";
                border = "#1e66f5";
                border_width = 2;
                corner_r = 0;
                padding = 10;
                separator = "  ";
                menu = {
                  t = {
                    desc = "tobi";
                    cmd = "echo t > \"$CHOICE_FILE\"";
                  };
                  s = {
                    desc = "slobi";
                    cmd = "echo s > \"$CHOICE_FILE\"";
                  };
                  d = {
                    desc = "draft";
                    cmd = "echo d > \"$CHOICE_FILE\"";
                  };
                };
              }
            )
          }
          choice=$(cat "$CHOICE_FILE")
          rm "$CHOICE_FILE"
          case "$choice" in
            t)
              reviewer="--reviewer TobiasPleyer"
              ;;
            s)
              reviewer="--reviewer bidigo"
              ;;
            d)
              draft="--draft"
              ;;
            *)
              echo "No valid choice made via wlr-which-key."
              exit 1
              ;;
          esac
        fi
        if [[ -n "$base" ]]; then
          gh pr create $reviewer $draft --head "$branch" --base "$base" --title "$desc" --fill
        else
          gh pr create $reviewer $draft --head "$branch" --title "$desc" --fill
        fi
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
          diff-formatter = lib.mkForce "delta";
          #show-cryptographic-signatures = true;
        };
        merge-tools.delta = {
          program = "${lib.getExe config.programs.delta.package}";
          diff-args = [
            "--light"
            "$left"
            "$right"
          ];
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
        core.editor = "vim";
        init.defaultBranch = "main";
        push.autoSetupRemote = true;
        user = {
          email = "mail@maralorn.de";
          name = "maralorn";
        };
      };
    };

    delta = {
      enable = true;
      enableGitIntegration = true;
      enableJujutsuIntegration = true;
      options.delta.light = true;
    };
  };
}
