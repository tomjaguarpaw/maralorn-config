{ pkgs, ... }:
{
  users.defaultUserShell = pkgs.zsh;

  programs = {
    direnv = {
      enable = true;
      silent = true;
      settings.global.warn_timeout = "1h";
    };
    starship = {
      enable = true;
      settings = {
        add_newline = false;
        right_format = "$cmd_duration$direnv$nix_shell$haskell$time";
        # $all covers every module not named in format, so this only moves env_var to the front.
        # claude-sandbox is the only thing that sets CLAUDE_SANDBOX and env_var renders nothing
        # when its variable is unset, so the badge marks a sandboxed shell and no other.
        format = "$env_var$all";
        env_var.CLAUDE_SANDBOX = {
          variable = "CLAUDE_SANDBOX";
          format = "[󰚩](bold yellow) ";
        };
        time.disabled = false;
        line_break.disabled = true;
        nix_shell.disabled = true;
        character = {
          success_symbol = "[λ](bold green)";
          error_symbol = "[λ](bold red)";
        };
        git_branch.disabled = true;
        git_commit.disabled = true;
        git_status.disabled = true;
        aws.disabled = true;
        direnv.disabled = false;
        time.format = "[$time]($style)";
        username.format = "[$user]($style) ";
        hostname.format = "[$ssh_symbol$hostname]($style) ";
        custom =
          let
            templates = builtins.toFile "starship-jj-templates" ''
              [template-aliases]
              "quote(x)" = """
                surround("\\"","\\"",x)
              """
              "branchinfo(x)" = """
                  separate(" ",
                    x.bookmarks().map(|y| trunc(y.name())).join(" "),
                    x.tags().map(|y| trunc(y.name())).join(" "),
                  )
              """
              "trunc(x)" = """
                if(
                   x.substr(0, 24).starts_with(x),
                   x.substr(0, 24),
                   x.substr(0, 23) ++ "…"
                )
              """
              "parentinfo(x)" = """
                  x.parents().map(|p| coalesce(
                    branchinfo(p),
                    quote(trunc(p.description().first_line()))
                  )).join("󰜘 ")
              """
            '';
          in
          {
            jjtrouble = {
              when = "jj root";
              require_repo = true;
              command = ''
                jj log -r@ --limit=1 --ignore-working-copy --no-graph --color always  -T '
                  separate(" ",
                    if(conflict, "× "),
                    if(divergent, " "),
                    if(hidden, " "),
                  )
                '
              '';
              style = "red";
            };
            jjstate = {
              when = ''jj root && [ "$EUID" -ne 0 ]'';
              require_repo = true;
              command = ''
                jj log -r@ --limit=1 --no-graph -T "" --stat\
                  | tail -n1\
                  | sd "(\d+) files? changed, (\d+) insertions?\(\+\), (\d+) deletions?\(-\)" " \''${1}󱇨 \''${2}+ \''${3}-"\
                  | sd " 0." ""
              '';
              style = "blue";
            };
            jj = {
              when = "jj root";
              require_repo = true;
              command = ''
                jj log -r@ --limit=1 --config-file=${templates} --ignore-working-copy --no-graph --color always  -T '
                  coalesce(
                    surround("@ ",
                      " " ++ coalesce(
                        branchinfo(self),
                        surround("○ ","",parentinfo(self))
                      ),
                      quote(trunc(description.first_line()))
                    ),
                    surround("@ ","", branchinfo(self)),
                    "○ " ++ parentinfo(self)
                  )
                '
              '';
              style = "white";
            };
          };
      };
    };
    zsh = {
      enable = true;
      interactiveShellInit = ''
        export BAT_THEME="ansi"
        export MANROFFOPT="-c"
      '';
      shellInit = ''
        function set_terminal_title() {
          echo -en "\e]2;$@\a"
        }

        autoload -Uz chpwd_recent_dirs cdr add-zsh-hook
        add-zsh-hook chpwd chpwd_recent_dirs
        zstyle ':chpwd:*' recent-dirs-max 100
        # Pin the cdr file to $HOME. Its default is $ZDOTDIR/.chpwd-recent-dirs,
        # and ZDOTDIR moved to ~/.config/zsh with the hm 26.05 dotDir change,
        # which would otherwise break the hardcoded ~/.chpwd-recent-dirs readers below.
        zstyle ':chpwd:*' recent-dirs-file "$HOME/.chpwd-recent-dirs"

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
            jj git fetch --all-remotes --ignore-working-copy --color=always 2>&1 | sd -A "Nothing changed.\n" "" > "$fetched_file" &!
          fi
        }

        add-zsh-hook precmd jj_auto_fetch

        if [[ $PWD == "$HOME" && -e ~/.chpwd-recent-dirs ]] {
        	cd "$(head -n1 ~/.chpwd-recent-dirs | sed s/\\$// | sed s/\'//g)"
        }
        fzf-history-search() {
         LBUFFER=$( fc -l -1000000 | sed -E 's/ *[0-9]*\*? *//' | fzf +s --tac |  sed -E 's/\\/\\\\/g')
         zle redisplay
        }
        zle -N fzf-history-search
        bindkey '^R' fzf-history-search

        fzf-directory-history-search() {
         LBUFFER=$( sed "s/\\$//;s/'//g" ~/.chpwd-recent-dirs | fzf +s |  sed -E 's/\\/\\\\/g;s/^/cd /')
         zle redisplay
        }
        zle -N fzf-directory-history-search
        bindkey '^T' fzf-directory-history-search

        fzf-directory-search() {
         LBUFFER=$( fd -t d | fzf |  sed -E 's/\\/\\\\/g;s/^/cd /')
         zle redisplay
        }
        zle -N fzf-directory-search
        bindkey '^S' fzf-directory-search

        fzf-helix-search() {
         LBUFFER=$( fd -t f | fzf |  sed -E 's/\\/\\\\/g;s/^/vim /')
         zle redisplay
        }
        zle -N fzf-helix-search
        bindkey '^H' fzf-helix-search

        fzf-git-checkout() {
         LBUFFER=$( git branch --list | fzf |  sed -E 's/ \* //;s/^/git checkout /')
         zle redisplay
        }
        zle -N fzf-git-checkout
        bindkey '^G' fzf-git-checkout

        jwadd() {
          jj rebase -s work -d "all:heads(develop..work- | $1)"
        }

        jwsub() {
          jj rebase -s work -d "all:heads(develop..work- ~ develop+::($1))"
        }
      '';
      autosuggestions.enable = true;
      enableCompletion = true;
      syntaxHighlighting.enable = true;
      shellAliases = {
        nom-build-remote = "nom build --builders @$(builders-configurator $(hostname) --force)";
        nix-build-remote = "nix build --builders @$(builders-configurator $(hostname) --force)";
        nb = "nom build";
        nbr = "nom-build-remote";
        sj = "journalctl -efu";
        uj = "journalctl --user -efu";
        o = "xdg-open";
        s = "sudo systemctl";
        g = "set_terminal_title lazygit $(pwd); lazygit";
        j = "set_terminal_title jjui $(pwd); jjui";
        u = "systemctl --user";
        m = "man";
        r = "NIX_AUTO_RUN=1";
        git-nosign = "git commit.gpgsign=false";
        monatskonto = "nix run ~/git/monatskonto#default -- --config ~/git/kassen-daten/config.kdl";
      };
      histSize = 10000000;
      setOptions = [
        "HIST_FIND_NO_DUPS"
        "INC_APPEND_HISTORY"
      ];
    };
  };
}
