{
  config,
  lib,
  pkgs,
  ...
}:
let
  home = config.home.homeDirectory;

  # jj signs with an ssh key held by the agent in $XDG_RUNTIME_DIR, which the sandbox hides,
  # and without the agent even `jj git init` fails. jj reads every *.toml in a $JJ_CONFIG
  # directory in name order, so this layers overrides on top of the real user config;
  # sign the commits on the host with `jj sign` once you have reviewed them.
  # The author name marks the commit as the agent's while the address stays maralorn's, so
  # forgejo still attributes it to the account and the allowed-signers entry keeps matching.
  jjConfig = pkgs.runCommand "jj-sandbox-config" { } ''
    mkdir $out
    ln -s ${home}/.config/jj/config.toml $out/10-user.toml
    cat > $out/90-sandbox.toml <<EOF
    [user]
    name = "Claude (via maralorn)"
    email = "mail@maralorn.de"

    [signing]
    behavior = "drop"
    EOF
  '';

  # Reading the clipboard is a capability, not a convenience: hotkeys.nix pipes passwords
  # through wl-copy, so whatever can read the clipboard can read those too. The sandbox
  # therefore gets no compositor socket; `wl-paste` inside it is the shim below, which asks a
  # broker on the host, and the broker puts every read in front of a human first. Listing the
  # offered mime types is answered unprompted: type names are not content, and claude-code
  # probes for an image before every paste, so asking there too would mean two dialogs per
  # ctrl+v. Nothing shims wl-copy — claude-code emits the clipboard as an OSC 52 escape
  # sequence whatever tool it finds, and kitty acts on that, so copying out needs no host
  # access at all.
  # The socket lives in a directory of its own because the sandbox binds that directory, not
  # the socket: a bind mount pins an inode, so a sandbox that outlived a restart of the socket
  # unit would be holding the deleted one. Binding $XDG_RUNTIME_DIR itself is not an option —
  # that is where the ssh agent and the session bus are.
  clipboardDir = "claude-sandbox";
  clipboardSocket = "${clipboardDir}/clipboard.sock";

  clipboardBroker = pkgs.writeShellApplication {
    name = "claude-sandbox-clipboard-broker";
    runtimeInputs = builtins.attrValues {
      inherit (pkgs)
        coreutils
        fuzzel
        wl-clipboard
        ;
    };
    text = ''
      # stdin and stdout are the accepted connection, so stdout carries the answer and nothing
      # else; anything meant for a human goes to stderr and from there to the journal.
      read -r verb selection type || exit 0
      case "$selection" in
        clipboard) selection_args=() ;;
        primary) selection_args=(--primary) ;;
        *)
          echo "refusing a request for the unknown selection $selection" >&2
          exit 1
          ;;
      esac

      if [ "$verb" = list ]; then
        wl-paste "''${selection_args[@]}" --list-types
        exit 0
      fi
      if [ "$verb" != read ]; then
        echo "refusing the unknown request $verb" >&2
        exit 1
      fi
      case "$type" in
        */*) ;;
        *)
          echo "refusing a request for the unknown type $type" >&2
          exit 1
          ;;
      esac

      content=$(mktemp)
      trap 'rm -f "$content"' EXIT
      wl-paste "''${selection_args[@]}" --type "$type" --no-newline >"$content"
      bytes=$(stat -c %s "$content")
      case "$type" in
        # An image cannot be previewed in a menu entry, and text is exactly what may be a
        # password, so it is cut down to one printable line instead of shown in full.
        text/*) preview=$(tr '\n\t' '  ' <"$content" | tr -dc '[:print:]' | cut -c 1-80) ;;
        *) preview="$bytes bytes" ;;
      esac

      # --index keeps the answer independent of the preview text, and deny comes first so that
      # the preselected entry, a cancelled dialog and a timeout all mean the same thing.
      answer=$(printf 'deny\nallow: %s\n' "$preview" |
        timeout 120 fuzzel --dmenu --index --lines=2 \
          --prompt "give claude the $selection ($type, $bytes B)? " || true)
      echo "$verb $selection $type, $bytes B: answer=''${answer:-cancelled}" >&2
      if [ "$answer" = 1 ]; then
        cat "$content"
      fi
    '';
  };

  # claude-code asks `wl-paste -l` whether the clipboard holds an image and then fetches it
  # with `wl-paste --type <mime>`; a bare `wl-paste` is its text paste and middle click adds
  # --primary. Those are the only calls this has to understand.
  clipboardShim = pkgs.writeShellApplication {
    name = "wl-paste";
    runtimeInputs = builtins.attrValues {
      inherit (pkgs)
        coreutils
        socat
        ;
    };
    text = ''
      # The quotes are for shellcheck, which reads a bare read= as a botched assignment.
      verb="read"
      selection=clipboard
      type=text/plain
      while [ $# -gt 0 ]; do
        case "$1" in
          -l | --list-types) verb=list; shift ;;
          -p | --primary) selection=primary; shift ;;
          -t | --type) type="$2"; shift 2 ;;
          --type=*) type="''${1#--type=}"; shift ;;
          *) shift ;;
        esac
      done

      socket="''${XDG_RUNTIME_DIR:-/run/user/$(id -u)}/${clipboardSocket}"
      if [ ! -S "$socket" ]; then
        echo "wl-paste: no clipboard broker at $socket, so there is no clipboard here." >&2
        exit 1
      fi

      answer=$(mktemp)
      trap 'rm -f "$answer"' EXIT
      # The broker only answers once a human has decided, so -t has to outlive the dialog: it
      # is how long socat keeps reading after sending the request and closing its own end.
      printf '%s %s %s\n' "$verb" "$selection" "$type" |
        socat -t 300 - "UNIX-CONNECT:$socket" >"$answer"
      # A refusal and an empty clipboard both come back as no bytes at all, and both have to
      # look like failure, or claude-code saves a zero-byte file and calls it a pasted image.
      [ -s "$answer" ] || exit 1
      cat "$answer"
    '';
  };

  withClipboardShim = pkgs.writeShellApplication {
    name = "with-clipboard-shim";
    text = ''
      export PATH="${clipboardShim}/bin:$PATH"
      exec "$@"
    '';
  };

  # Runs inside bwrap, so the allow lands in the per-workspace direnv state. direnv exec first
  # reverts the env a host shell had loaded, PATH included, so the shim goes on PATH after it.
  sandboxInit = pkgs.writeShellApplication {
    name = "claude-sandbox-init";
    text = ''
      if [ -e "$CLAUDE_SANDBOX/.envrc" ]; then
        ${lib.getExe pkgs.direnv} allow "$CLAUDE_SANDBOX"
        exec ${lib.getExe pkgs.direnv} exec "$CLAUDE_SANDBOX" ${lib.getExe withClipboardShim} "$@"
      fi
      exec ${lib.getExe withClipboardShim} "$@"
    '';
  };

  # An agent must not be reachable under its bare name outside the sandbox, so `claude`,
  # `claude-simple`, `claude-gh` and `vim-ai` re-exec themselves through it. `unsandboxed` starts
  # with a store path rather than a name in PATH, so the wrapper cannot call itself; CLAUDE_SANDBOX,
  # set inside, ends the recursion.
  sandboxWrapper =
    name: sandboxArgs: unsandboxed:
    pkgs.writeShellApplication {
      inherit name;
      runtimeInputs = builtins.attrValues {
        inherit (pkgs)
          git
          jujutsu
          ;
      };
      text = ''
        if [ -n "''${CLAUDE_SANDBOX-}" ]; then
          exec ${unsandboxed} "$@"
        fi
        root=$(jj workspace root 2>/dev/null || git rev-parse --show-toplevel 2>/dev/null || true)
        if [ -z "$root" ]; then
          echo "${name}: not inside a jj or git workspace, so there is nothing to sandbox to." >&2
          exit 1
        fi
        exec ${lib.getExe claude-sandbox} ${lib.escapeShellArgs sandboxArgs} -C "$root" -- ${unsandboxed} "$@"
      '';
    };

  claudeCode = lib.getExe config.programs.claude-code.finalPackage;
  # Every claude session starts as the coordinator; claude-simple is the plain one. Claude's
  # subcommands accept the flag and ignore it.
  coordinator = "${claudeCode} --append-system-prompt-file ${config.programs.claude-code.skills.coordinate}";

  vim-ai = pkgs.writeShellApplication {
    name = "vim-ai-inner";
    runtimeInputs = builtins.attrValues { inherit (pkgs) jujutsu; };
    text = ''
      root=$(jj root --ignore-working-copy 2>/dev/null || true)
      if [ -z "$root" ]; then
        echo "vim-ai: not inside a jj repository; refusing to start AI nvim." >&2
        exit 1
      fi
      if [ ! -e "$root/AGENTS.md" ]; then
        echo "vim-ai: no AGENTS.md at workspace root ($root); refusing to start AI nvim." >&2
        exit 1
      fi
      exec env NVIM_AI=1 nvim "$@"
    '';
  };

  # Takes a realpath'ed workspace root and prints two lines: the repo dir its workspaces share
  # (.jj/repo or the git common dir), then the agent-state store for that repo, creating the
  # store and its Backlog.md config if needed. Shared by claude-sandbox and the backlog wrapper.
  claude-agents-store = pkgs.writeShellApplication {
    name = "claude-agents-store";
    runtimeInputs = builtins.attrValues {
      inherit (pkgs)
        coreutils
        git
        ;
    };
    text = ''
      if [ $# -ne 1 ]; then
        echo "usage: claude-agents-store ROOT" >&2
        exit 2
      fi
      root="$1"

      # Key on the repo, not the workspace, so every workspace shares one agent-state store.
      # .jj/repo is a directory in the primary workspace but a file holding a .jj-relative path in
      # a secondary one.
      agents_repo="$root/.jj/repo"
      if [ -d "$agents_repo" ]; then
        agents_repo=$(realpath "$agents_repo")
      elif [ -f "$agents_repo" ]; then
        agents_repo=$(realpath "$root/.jj/$(cat "$agents_repo")")
      else
        agents_repo=$(git -C "$root" rev-parse --path-format=absolute --git-common-dir)
      fi
      agents_primary=''${agents_repo%/.jj/repo}
      agents_primary=''${agents_primary%/.git}

      # ~/git/config -> ~/git/agent-state/config; the ?* keeps a repo at ~/git itself out.
      case "$agents_primary" in
        "$HOME"/git/?*) agents_key=''${agents_primary#"$HOME"/git/} ;;
        *) agents_key="_elsewhere/$(printf %s "''${agents_primary#/}" | tr / _)" ;;
      esac

      # Refuse the store itself: it would nest, and hand the agent the .git these binds withhold.
      case "$agents_key" in
        agent-state | agent-state/*)
          echo "claude-agents-store: $agents_primary is the agent state store itself; refusing." >&2
          exit 1
          ;;
      esac
      agents="$HOME/git/agent-state/$agents_key"
      mkdir -p "$agents/backlog"
      # Left unescaped: Backlog.md's config parser isn't a real YAML parser, it only strips
      # quote characters and keeps backslashes verbatim, so backslash-escaping a quote here
      # would corrupt the name instead of protecting it.
      project_name=$(basename "$agents")
      [ -e "$agents/backlog/config.yml" ] || cat > "$agents/backlog/config.yml" <<EOF
      ${backlogConfig}
      EOF

      printf '%s\n%s\n' "$agents_repo" "$agents"
    '';
  };

  # Backlog.md requires a project_name, but the store itself carries no name of its own;
  # claude-agents-store fills in $project_name here, in an unquoted heredoc, at bootstrap time.
  # Trailing newline stripped so the heredoc that writes this out ends in exactly one.
  backlogConfig = lib.removeSuffix "\n" ''
    project_name: "$project_name"
    default_status: "new"
    statuses: ["new", "plan-signoff", "question", "approved", "blocked", "in-review", "rollout", "done"]
    labels: []
    date_format: yyyy-mm-dd hh:mm
    remote_operations: false
    auto_commit: false
    # Skips the git remote checks Backlog.md otherwise runs on every command; the store is a
    # bind-mounted directory, not a git repository of its own.
    filesystem_only: true
    check_active_branches: false
    task_prefix: "task"
  '';

  # Backlog.md needs a project root with its own backlog/config.yml below it (claude-agents-store
  # writes it into the store; no root-level backlog.config.yml is ever written, so nothing touches
  # a tracked file); pointing BACKLOG_CWD at the agent-state store makes that store the root,
  # shared by every jj workspace of the repo the way the queue used to be.
  backlog = pkgs.writeShellApplication {
    name = "backlog";
    runtimeInputs = builtins.attrValues {
      inherit (pkgs)
        coreutils
        git
        jujutsu
        ;
    };
    text = ''
      if [ -n "''${CLAUDE_SANDBOX-}" ]; then
        store="$CLAUDE_SANDBOX/.agents"
      else
        ws_root=$(jj workspace root 2>/dev/null || git rev-parse --show-toplevel 2>/dev/null || true)
        if [ -z "$ws_root" ]; then
          echo "backlog: not inside a jj or git workspace" >&2
          exit 1
        fi
        store=$(${lib.getExe claude-agents-store} "$(realpath "$ws_root")")
        store=''${store#*$'\n'}
      fi

      export BACKLOG_CWD="$store"
      exec ${lib.getExe pkgs.backlog-md} "$@"
    '';
  };

  claude-sandbox = pkgs.writeShellApplication {
    name = "claude-sandbox";
    runtimeInputs = builtins.attrValues {
      inherit (pkgs)
        bubblewrap
        coreutils
        git
        jujutsu
        ;
    };
    text = ''
      usage() {
        cat >&2 <<EOF
      usage: claude-sandbox [--gh] [-C DIR] [COMMAND [ARGS...]]

      Run COMMAND (default: an interactive zsh) in a sandbox whose only writable project
      directory is DIR, defaulting to the jj or git workspace root of the current directory.
      If DIR has an .envrc, it is allowed inside the sandbox only and COMMAND runs in its direnv
      environment.
      The rest of \$HOME — ssh keys, gnupg, Maildir, keyrings, the password manager, every
      other repo — is not mounted. Commits made inside are unsigned; sign them on the host.
      With --gh, the GitHub token from the password manager is passed in as GH_TOKEN;
      otherwise no GitHub token reaches the sandbox.
      EOF
      }

      root=""
      gh=""
      while [ $# -gt 0 ]; do
        case "$1" in
          -C)
            if [ $# -lt 2 ]; then
              usage
              exit 1
            fi
            root="$2"
            shift 2
            ;;
          --gh) gh=1; shift ;;
          -h | --help) usage; exit 0 ;;
          --) shift; break ;;
          *) break ;;
        esac
      done
      if [ $# -eq 0 ]; then
        set -- ${lib.getExe pkgs.zsh}
      fi

      if [ -z "$root" ]; then
        root=$(jj workspace root 2>/dev/null || git rev-parse --show-toplevel 2>/dev/null || pwd)
      fi
      root=$(realpath "$root")
      runtime="/run/user/$(id -u)"
      if [ ! -d "$root" ]; then
        echo "claude-sandbox: not a directory: $root" >&2
        exit 1
      fi

      # Anything the sandbox can write must never be read back by a tool running outside it:
      # a planted nvim plugin or direnv allow-entry would execute on the host. So editor state
      # and direnv state get a per-workspace copy instead of the real one, which also keeps
      # them warm across runs of the same workspace. The nix cache is the exception: it is the
      # real one, because sharing it keeps fetches and evaluation warm across workspaces and
      # the sandbox is a signal of boundaries, not a strict one. Another exception is
      # share-nvim/site, where home-manager installs lazy.nvim: nvim cannot start
      # without it, so it is bound back in read-only below.
      state="$HOME/.local/state/claude-sandbox/$(echo "$root" | tr / _)"
      mkdir -p "$HOME/.cache/nix" "$state/share-nvim" "$state/state-nvim" "$state/share-direnv" \
        "$state/cache-hie-bios" "$state/cache-ghcide"

      # Line 1 is the shared repo dir, needed for repo_bind below; line 2 is the store.
      store_paths=$(${lib.getExe claude-agents-store} "$root")
      agents_repo=''${store_paths%%$'\n'*}
      agents=''${store_paths#*$'\n'}

      # bwrap would create the mountpoint, but $root is a real bind so it would land on disk and
      # look like an empty store from outside.
      mkdir -p "$root/.agents"
      if [ ! -e "$root/.agents/README" ]; then
        echo "Mountpoint. Inside claude-sandbox this is $agents; outside it is empty." \
          > "$root/.agents/README"
      fi

      # Without this, jj in a secondary workspace fails: its .jj/repo points outside $root, and so
      # does the .git of a colocated repo, which store/git_target names relative to store/. Writable
      # because jj writes the operation log. The primary working copy stays unbound so that the two
      # working copies remain isolated while sharing history.
      repo_bind=()
      case "$agents_repo/" in
        "$root"/*) ;;
        *) repo_bind=(--bind "$agents_repo" "$agents_repo") ;;
      esac
      if [ -f "$agents_repo/store/git_target" ]; then
        git_store=$(cd "$agents_repo/store" && realpath "$(cat git_target)")
        case "$git_store/" in
          "$root"/* | "$agents_repo"/*) ;;
          *) repo_bind+=(--bind "$git_store" "$git_store") ;;
        esac
      fi

      # A secondary workspace shares the primary checkout's untracked local settings, so
      # permissions granted in one session hold in all of them.
      primary=''${agents_repo%/.jj/repo}
      primary=''${primary%/.git}
      local_settings=".claude/settings.local.json"
      if [ "$primary" != "$root" ] && [ -f "$primary/$local_settings" ]; then
        repo_bind+=(--bind "$primary/$local_settings" "$root/$local_settings")
      fi

      token_env=(--unsetenv GH_TOKEN)
      if [ -n "$gh" ]; then
        GH_TOKEN=$(${lib.getExe config.programs.rbw.package} get github-claude-pat)
        export GH_TOKEN
        token_env=()
      fi

      # claude and vim-ai are routinely started from a subdirectory, and only the workspace root
      # can be the sandbox root, so the two are tracked separately.
      chdir="$root"
      cwd=$(realpath "$PWD")
      case "$cwd/" in "$root"/*) chdir="$cwd" ;; esac

      # /bin/sh and /usr/bin/env are single NixOS-provided symlinks into the store, but plenty
      # of things reach for them by absolute path — node's child_process.exec, which claude-code
      # uses for the statusline, always spawns /bin/sh -c and silently renders nothing without it.
      #
      # Unsetting WAYLAND_DISPLAY and DISPLAY is what keeps the shimmed wl-paste in play:
      # claude-code only reaches for wl-copy or for its own native clipboard code when it sees
      # one of them, and neither can work through a sandbox that has no compositor socket.
      #
      # ZDOTDIR normally comes from ~/.zshenv, a home-manager symlink that the tmpfs over $HOME
      # hides, and without it zsh reads no user config at all — no starship prompt, no aliases.
      #
      # pipewire-0 is the microphone for /voice, which records via ALSA's pipewire plugin. Unlike
      # the clipboard it is bound as a socket, so a sandbox outliving a pipewire restart goes deaf.
      exec bwrap \
        --ro-bind /nix/store /nix/store \
        --ro-bind /nix/var/nix/daemon-socket /nix/var/nix/daemon-socket \
        --ro-bind /nix/var/nix/profiles /nix/var/nix/profiles \
        --ro-bind /etc /etc \
        --ro-bind /bin /bin \
        --ro-bind /usr/bin /usr/bin \
        --ro-bind /run/current-system /run/current-system \
        --ro-bind /run/nscd /run/nscd \
        --ro-bind /run/systemd/resolve /run/systemd/resolve \
        --proc /proc \
        --dev /dev \
        --tmpfs /tmp \
        --tmpfs "$runtime" \
        --ro-bind-try "$runtime/${clipboardDir}" "$runtime/${clipboardDir}" \
        --ro-bind-try "$runtime/pipewire-0" "$runtime/pipewire-0" \
        --tmpfs "$HOME" \
        --tmpfs "$HOME/.persist" \
        --ro-bind "$HOME/.config/git" "$HOME/.config/git" \
        --ro-bind "$HOME/.config/jj" "$HOME/.config/jj" \
        --ro-bind "$HOME/.config/nvim" "$HOME/.config/nvim" \
        --ro-bind "$HOME/.config/zsh" "$HOME/.config/zsh" \
        --bind "$HOME/.claude" "$HOME/.claude" \
        --bind "$HOME/.cache/nix" "$HOME/.cache/nix" \
        --bind "$state/cache-hie-bios" "$HOME/.cache/hie-bios" \
        --bind "$state/cache-ghcide" "$HOME/.cache/ghcide" \
        --bind "$state/share-direnv" "$HOME/.local/share/direnv" \
        --bind "$state/share-nvim" "$HOME/.local/share/nvim" \
        --ro-bind "$HOME/.local/share/nvim/site" "$HOME/.local/share/nvim/site" \
        --bind "$state/state-nvim" "$HOME/.local/state/nvim" \
        --bind "$root" "$root" \
        --bind "$agents" "$root/.agents" \
        "''${repo_bind[@]}" \
        "''${token_env[@]}" \
        --setenv CLAUDE_SANDBOX "$root" \
        --setenv CBM_ALLOWED_ROOT "$root" \
        --setenv JJ_CONFIG ${jjConfig} \
        --setenv ZDOTDIR "$HOME/.config/zsh" \
        --unsetenv DBUS_SESSION_BUS_ADDRESS \
        --unsetenv DISPLAY \
        --unsetenv GITHUB_TOKEN \
        --unsetenv KITTY_LISTEN_ON \
        --unsetenv SSH_AUTH_SOCK \
        --unsetenv WAYLAND_DISPLAY \
        --unshare-cgroup \
        --unshare-ipc \
        --unshare-pid \
        --unshare-uts \
        --die-with-parent \
        --chdir "$chdir" \
        ${lib.getExe sandboxInit} "$@"
    '';
  };
in
{
  # A sandbox for coding agents: the workspace, ~/.claude and the host's ~/.cache/nix are
  # writable, the nix daemon is reachable so `nix build` and `nix develop` work, and nothing else
  # of $HOME exists inside.
  # Handing out the daemon socket is only safe because this user is not in nix.settings
  # trusted-users: an untrusted client cannot pass `--option sandbox false`, so it cannot get
  # the daemon to build a derivation that reads the parts of $HOME hidden here.
  home.packages = [
    claude-sandbox
    backlog
    (sandboxWrapper "vim-ai" [ ] (lib.getExe vim-ai))
    # programs.claude-code puts its own bin/claude in the same profile; hiPrio settles that
    # collision in favour of the wrapper.
    (lib.hiPrio (sandboxWrapper "claude" [ ] coordinator))
    (sandboxWrapper "claude-gh" [ "--gh" ] coordinator)
    (sandboxWrapper "claude-simple" [ ] claudeCode)
  ];

  # One coding session per Backlog task, always picked from an fzf menu: workspace name =
  # lowercased task id (task-12), dir = "<default workspace root>-<id>".
  programs.zsh.siteFunctions = {
    cw = ''
      local root id choice title ws f tmp cur tasks open name dir jjrefs ref
      local -a live ids refs revs launch
      # The base path for new task workspaces is always the default workspace's root, so running
      # cw from inside an existing task workspace does not nest names.
      root=$(jj workspace root --name default) || return
      # Never pruned: the workspace cw is run from.
      cur=$(jj workspace root 2>/dev/null)
      # Every task that is not done is listed, blocked ones included so the user can re-enter them;
      # archived tasks are already absent from `task list`.
      tasks=$(${lib.getExe backlog} task list --json) || return
      open=$(print -r -- "$tasks" |
        ${lib.getExe pkgs.jq} -r '.tasks[] | select(.status != "done") | [(.id | ascii_downcase), .status, .title] | @tsv') || return
      live=(''${(f)open})
      live=(''${live%%$'\t'*})
      # The jj:<change id> references cw keeps on a task: the change its pruned workspace was on.
      jjrefs='.tasks[] | select((.id | ascii_downcase) == $id) | .references[] | select(startswith("jj:"))'
      # Every task-N workspace but the one cw runs from goes once nothing works in it. For an open
      # task the change it was on is recorded on the task first, so cw can recreate it there; done
      # tasks lose that record. `jj status` snapshots the working copy first, so edits not yet
      # snapshotted reach jj history before the directory goes. An empty listing (say, a freshly
      # bootstrapped store) prunes nothing.
      if print -r -- "$tasks" | ${lib.getExe pkgs.jq} -e '.tasks | length > 0' >/dev/null; then
        jj workspace list -T 'name ++ "\n"' | while IFS= read -r name; do
          [[ $name == task-<-> && $root-$name != "$cur" ]] || continue
          # Committed changes survive forget and rm -rf; only work still going on in the
          # directory could be lost. A sandboxed agent counts too: the sandbox binds the
          # workspace at its own realpath, so its working directory reads the same from here.
          dir=$root-$name
          dir=''${dir:A}
          if [[ -d $dir && -n $(find /proc -mindepth 2 -maxdepth 2 -name cwd \( -lname "$dir" -o -lname "$dir/*" \) -print -quit 2>/dev/null) ]]; then
            print -ru2 -- "cw: kept $name: a process is still working in it"
            continue
          fi
          if [[ -d $root-$name ]]; then
            jj -R "$root-$name" status >/dev/null
          fi &&
            if (( ''${live[(Ie)$name]} )); then
              # Forget abandons an empty, undescribed @, so its parent is what is kept then.
              ids=(''${(f)"$(jj log --no-graph -r "coalesce($name@ ~ (empty() & description(exact:\"\")), $name@-)" -T 'change_id ++ "\n"')"}) &&
                refs=(''${(f)"$(print -r -- "$tasks" | ${lib.getExe pkgs.jq} -r --arg id "$name" "$jjrefs")"}) &&
                ${lib.getExe backlog} task edit "$name" --remove-ref=''${^refs} --add-ref=jj:''${^ids} >/dev/null
            fi &&
            jj workspace forget "$name" &&
            rm -rf -- "$root-$name" &&
            print -r -- "cw: pruned $name" || print -ru2 -- "cw: could not prune $name"
        done
        print -r -- "$tasks" |
          ${lib.getExe pkgs.jq} -r '.tasks[] | select(.status == "done") | .id as $id | .references[] | select(startswith("jj:")) | [$id, .] | @tsv' |
          while IFS=$'\t' read -r name ref; do
            ${lib.getExe backlog} task edit "$name" --remove-ref="$ref" >/dev/null
          done
      fi
      choice=$({
        print -r -- $'new\t\t(fresh task)'
        [[ -n $open ]] && print -r -- "$open"
      } | ${lib.getExe pkgs.fzf} --delimiter=$'\t' --with-nth=1.. --prompt='task> ') || return
      id=''${choice%%$'\t'*}
      if [[ $id == new ]]; then
        read -r "title?title: " && [[ -n $title ]] || return
        id=$(${lib.getExe backlog} task create -- "$title" | sed -n 's/^Created task //p') || return
        id=''${id:l}
        [[ -n $id ]] || return
      fi
      ws="$root-$id"
      if [[ ! -d $ws ]]; then
        # Back onto the change a pruned workspace of this task was on while that is still there,
        # unambiguous and not landed; else fork from the default workspace's parent, not the
        # current workspace's, so task workspaces never stack on each other, wherever cw is run from.
        refs=(''${(f)"$(${lib.getExe backlog} task "$id" --json | ${lib.getExe pkgs.jq} -r '.task.references[] | select(startswith("jj:"))')"})
        revs=()
        if (( $#refs )); then
          revs=(''${(f)"$(jj log --no-graph -r "(change_id(''${(j:) | change_id(:)''${refs#jj:}})) & mutable()" -T 'commit_id ++ "\n"')"})
          (( $#revs == $#refs )) || revs=()
        fi
        (( $#revs )) || revs=(default@-)
        jj workspace add --name "$id" --revision=''${^revs} "$ws" || return
        [[ ! -e $ws/.envrc ]] || ${lib.getExe pkgs.direnv} allow "$ws"
        (( ! $#refs )) || ${lib.getExe backlog} task edit "$id" --remove-ref=''${^refs} >/dev/null
      fi
      # Pre-accept Claude Code's per-directory trust dialog, which every new workspace path would
      # otherwise raise. Running sessions rewrite this file from memory, so one may drop the key
      # again; the only cost is that the dialog shows once.
      f=${config.home.sessionVariables.CLAUDE_CONFIG_DIR}/.claude.json
      if ! ${lib.getExe pkgs.jq} -e --arg p "$ws" '.projects[$p].hasTrustDialogAccepted' "$f" >/dev/null 2>&1; then
        tmp=$(mktemp "$f.XXXXXX") &&
          if [[ -s $f ]]; then
            ${lib.getExe pkgs.jq} --arg p "$ws" '.projects[$p].hasTrustDialogAccepted = true' "$f"
          else
            ${lib.getExe pkgs.jq} -n --arg p "$ws" '.projects[$p].hasTrustDialogAccepted = true'
          fi >"$tmp" &&
          mv -- "$tmp" "$f" ||
          { [[ -n $tmp ]] && rm -f -- "$tmp"; print -ru2 -- "cw: could not pre-trust $ws"; }
      fi
      cd "$ws" || return
      # The dev shell is built here, on the host, because the sandbox often cannot build it; the
      # sandbox's direnv exec then hits the warm cache in $ws/.direnv.
      launch=(claude)
      if [[ -e .envrc ]]; then
        if ${lib.getExe pkgs.direnv} status --json | ${lib.getExe pkgs.jq} -e '.state.foundRC.allowed == 0' >/dev/null; then
          launch=(${lib.getExe pkgs.direnv} exec "$ws" claude)
        else
          print -ru2 -- "cw: $ws/.envrc is not allowed on the host; starting claude without a host-built dev shell"
        fi
      fi
      # Re-entering starts a fresh session too; the task state is on disk.
      $launch "Load ''${id:u} and tell me where we stand."
    '';
  };

  # Socket activation is the point: the broker exists only for as long as one request takes,
  # so no daemon sits on the clipboard, and the sandbox is handed a single socket rather than
  # anything it could enumerate the session with.
  # Only the handler needs a compositor, so the socket itself is tied to nothing graphical:
  # sockets.target is already up when home-manager activates, which is what makes a new socket
  # start there and then, and a request made without a session is denied rather than answered.
  systemd.user.sockets.claude-sandbox-clipboard = {
    Unit.Description = "clipboard broker for claude-sandbox";
    Socket = {
      ListenStream = "%t/${clipboardSocket}";
      SocketMode = "0600";
      RuntimeDirectory = clipboardDir;
      RuntimeDirectoryMode = "0700";
      # Without this the directory, and with it the sandbox's bind mount, goes when the socket
      # unit stops.
      RuntimeDirectoryPreserve = "yes";
      Accept = true;
    };
    Install.WantedBy = [ "sockets.target" ];
  };

  systemd.user.services."claude-sandbox-clipboard@" = {
    Unit.Description = "a clipboard request from claude-sandbox";
    Service = {
      ExecStart = lib.getExe clipboardBroker;
      StandardInput = "socket";
      StandardOutput = "socket";
      StandardError = "journal";
    };
  };
}
