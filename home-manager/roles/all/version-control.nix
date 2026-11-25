{
  pkgs,
  lib,
  config,
  ...
}:
let
  selectPushRemote = ''
    remote="origin"
    maralorn_remote=$(jj --ignore-working-copy git remote list | grep 'github\.com[:/]maralorn/' | head -n1 | awk '{print $1}' || true)
    if [[ "$maralorn_remote" != "" && "$maralorn_remote" != "origin" ]]; then
      remote="$maralorn_remote"
    fi
  '';
  jprune = pkgs.writeShellScriptBin "jprune" ''
    set -e -o pipefail
    jj=(jj)
    background=false
    if [[ "$1" == "--background" ]]; then
      background=true
      jj=(jj --ignore-working-copy --quiet)
    fi
    ${selectPushRemote}
    if [[ "$background" == "false" ]]; then
      jj git fetch --all-remotes
    fi
    merged=$("''${jj[@]}" log --no-graph -r "remote_bookmarks(remote=exact:\"$remote\") & ::(trunk() | trunks())" \
      -T "remote_bookmarks.filter(|b| b.remote() == \"$remote\" && b.tracked() && (b.name().starts_with(\"maralorn/\") || b.name().starts_with(\"mott/\")) && (b.synced() || !b.tracking_present())).map(|b| if(b.tracking_present(), \"local \", \"remote \") ++ b.name() ++ \"\n\").join(\"\")")
    if [[ -z "$merged" ]]; then
      if [[ "$background" == "false" ]]; then
        echo "No merged bookmarks on $remote."
      fi
      exit 0
    fi
    names=()
    local_names=()
    while read -r where name; do
      names+=("$name")
      if [[ "$where" == "local" ]]; then
        local_names+=("$name")
      fi
    done <<< "$merged"
    if (( ''${#local_names[@]} > 0 )); then
      "''${jj[@]}" bookmark delete "''${local_names[@]/#/exact:}"
    fi
    "''${jj[@]}" git push --remote "$remote" "''${names[@]/#/--bookmark=exact:}"
    printf 'Removed %s\n' "''${names[@]}"
  '';
in
{
  home.packages = builtins.attrValues {
    inherit (pkgs)
      jjui
      jj-pre-push
      ;
    inherit jprune;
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

      ${selectPushRemote}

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
        created=$(fj pr create --autofill --head "$branch" "$desc" | tee /dev/stderr)
        if [[ "$(git remote get-url --push "$remote")" == *code.maralorn.de[:/]maralorn/config ]]; then
          fj pr edit "$(sed -nE 's/^created pull request #[^0-9]*([0-9]+).*/\1/p' <<< "$created")" labels --add merge-queue
        fi
      elif gh repo view 2> /dev/null > /dev/null; then
        reviewer=""
        draft=""
        if [[ "$is_heilmannsoftware" == "true" ]]; then
          export CHOICE_FILE=$(mktemp)
          ${lib.getExe pkgs.wlr-which-key} ${
            pkgs.writeText "jpr-menu.yaml" (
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
  xdg.configFile."jjui/config.toml".source =
    let
      mkCommand =
        {
          name,
          lua,
          seq,
          desc,
        }:
        {
          action = { inherit name lua; };
          binding = {
            action = name;
            scope = "revisions";
            inherit seq desc;
          };
        };
      commands = [
        (mkCommand {
          name = "jj-push";
          lua = ''
            jj_async("push")
            revisions.refresh()
          '';
          seq = [
            ","
            "p"
            "a"
          ];
          desc = "jj push";
        })
        (mkCommand {
          name = "jj-push-bookmark";
          lua = ''
            jj_async("push", "-r", context.change_id())
            revisions.refresh()
          '';
          seq = [
            ","
            "p"
            "b"
          ];
          desc = "jj push selected bookmark(s)";
        })
        (mkCommand {
          name = "pull-request";
          lua = ''jj_interactive("pr", context.change_id())'';
          seq = [
            ","
            "p"
            "r"
          ];
          desc = "pull request";
        })
        (mkCommand {
          name = "resolve-mergiraf";
          lua = ''
            jj_async("resolve", "-r", context.change_id(), "--tool", "mergiraf")
            revisions.refresh()
          '';
          seq = [
            ","
            "m"
          ];
          desc = "resolve with mergiraf";
        })
        (mkCommand {
          name = "resolve-meld";
          lua = ''
            jj_async("resolve", "-r", context.change_id())
            revisions.refresh()
          '';
          seq = [
            ","
            "r"
          ];
          desc = "resolve with meld";
        })
        (mkCommand {
          name = "simplify-parents";
          lua = ''
            jj_async("simplify-parents", "-r", context.change_id())
            revisions.refresh()
          '';
          seq = [
            ","
            "s"
          ];
          desc = "simplify parents";
        })
        (mkCommand {
          name = "fix";
          lua = ''
            jj_async("fix", "-s", context.change_id())
            revisions.refresh()
          '';
          seq = [
            ","
            "f"
          ];
          desc = "fix";
        })
      ];
    in
    (pkgs.formats.toml { }).generate "config.toml" {
      preview = {
        show_at_bottom = true;
        show_at_start = true;
      };
      ui = {
        auto_refresh_interval = 5;
        tracer.enabled = true;
      };
      graph.batch_size = 80; # My monitor is really big.
      actions = map (c: c.action) commands;
      bindings = map (c: c.binding) commands;
    };
  programs = {
    zsh.initContent = ''
      autoload -Uz add-zsh-hook
        # Auto-fetch jj repos before prompt
        function jj_auto_fetch() {
          local jj_root=$(jj root 2>/dev/null)
          if [[ -z "$jj_root" ]]; then
            return
          fi

          local fetched_file="$jj_root/.jj/fetched"
          local current_time=$(date +%s)
          local fetch_threshold=300  # 5 minutes in seconds
          local should_fetch=false
          if [[ ! -f "$fetched_file" ]]; then
            should_fetch=true
          else
            local file_time=$(stat -c %Y "$fetched_file" 2>/dev/null || echo 0)
            local time_diff=$((current_time - file_time))
            if [[ $time_diff -ge $fetch_threshold ]]; then
              should_fetch=true
            fi
            if [[ -s "$fetched_file" ]]; then
              if [[ $time_diff -gt 60 ]]; then
                local age_display=""
                if [[ $time_diff -ge 86400 ]]; then
                  local days=$((time_diff / 86400))
                  age_display="''${days}d"
                elif [[ $time_diff -ge 3600 ]]; then
                  local hours=$((time_diff / 3600))
                  age_display="''${hours}h"
                else
                  local minutes=$((time_diff / 60))
                  age_display="''${minutes}m"
                fi
                echo "Background fetch results (''${age_display} ago):"
              else
                echo "Background fetch results:"
              fi
              cat "$fetched_file"
              : > "$fetched_file"  # Clear the file
            fi
          fi

          if [[ "$should_fetch" == "true" ]]; then
            { jj git fetch --all-remotes --ignore-working-copy --color=always && ${lib.getExe jprune} --background; } 2>&1 | sd -A '^Fetching from Git remotes: .*\n|Nothing changed\.\n' "" > "$fetched_file" &!
          fi
        }

        add-zsh-hook precmd jj_auto_fetch
    '';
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
        # No trailing slash, so the pattern also covers a symlink, which jj would track for good.
        ".agents"
        ".workspaces"
        "hls.json"
        "result"
        ".claude/settings.local.json"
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
      options = {
        light = true;
        plus-style = ''syntax "#d1e7fd"'';
        plus-emph-style = ''syntax "#99ccff"'';
        minus-style = ''syntax "#ffe9e9"'';
        minus-emph-style = ''syntax "#ffcccc"'';
      };
    };
  };
}
