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

  # Runs inside bwrap, so the allow lands in the sandbox's direnv state. direnv exec first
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
  # `claude-simple` and `vim-ai` re-exec themselves through it. `unsandboxed` starts with a store
  # path rather than a name in PATH, so the wrapper cannot call itself; CLAUDE_SANDBOX, set inside,
  # ends the recursion.
  sandboxWrapper =
    name: unsandboxed:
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
        exec ${lib.getExe claude-sandbox} -C "$root" -- ${unsandboxed} "$@"
      '';
    };

  claudeCode = lib.getExe config.programs.claude-code.finalPackage;
  coordinatorCompactInstructions = pkgs.writeShellScript "coordinator-compact-instructions" ''
    if ${lib.getExe pkgs.jq} -e 'has("agent_id")' >/dev/null 2>&1; then
      exit 0
    fi
    cat ${./claude-code/compact-instructions.md}
  '';
  coordinatorBacklogQueue = pkgs.writeShellScript "coordinator-backlog-queue" ''
    session=$(${lib.getExe pkgs.jq} -r .session_id)
    ${lib.getExe backlog} task list -a "@$session" --exclude-status done --plain || true
  '';
  coordinatorSettings = pkgs.writeText "coordinator-settings.json" (
    builtins.toJSON {
      autoCompactWindow = 133000;
      hooks = {
        PreCompact = [
          {
            hooks = [
              {
                type = "command";
                command = "${coordinatorCompactInstructions}";
              }
            ];
          }
        ];
        SessionStart = [
          {
            matcher = "compact";
            hooks = [
              {
                type = "command";
                command = "${coordinatorBacklogQueue}";
              }
            ];
          }
        ];
      };
    }
  );
  # Every claude session starts as the coordinator, with its compaction settings; claude-simple is
  # the plain one. Claude's subcommands accept the flags and ignore them.
  coordinator = "${lib.getExe' pkgs.coreutils "env"} CLAUDE_CODE_PLUGIN_DIR_WATCH=0 ${claudeCode} --append-system-prompt-file ${./claude-code/coordinator.md} --settings ${coordinatorSettings} --plugin-dir ${
    builtins.path {
      name = "session";
      path = ./claude-code/plugins/session;
      filter =
        path: _:
        !builtins.elem (baseNameOf path) [
          "register.test.tsx"
          "tsconfig.json"
        ];
    }
  }";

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

  # Takes a realpath'ed workspace root and prints the primary checkout of its repo, which for a
  # .workspaces/<name> workspace is the repo it lives in.
  claude-primary-checkout = pkgs.writeShellApplication {
    name = "claude-primary-checkout";
    runtimeInputs = builtins.attrValues {
      inherit (pkgs)
        coreutils
        git
        ;
    };
    text = ''
      if [ $# -ne 1 ]; then
        echo "usage: claude-primary-checkout ROOT" >&2
        exit 2
      fi
      root="$1"

      # .jj/repo is a directory in the primary workspace but a file holding a .jj-relative path in
      # a secondary one.
      repo_dir="$root/.jj/repo"
      if [ -d "$repo_dir" ]; then
        repo_dir=$(realpath "$repo_dir")
      elif [ -f "$repo_dir" ]; then
        repo_dir=$(realpath "$root/.jj/$(cat "$repo_dir")")
      else
        repo_dir=$(git -C "$root" rev-parse --path-format=absolute --git-common-dir)
      fi
      primary=''${repo_dir%/.jj/repo}
      primary=''${primary%/.git}
      printf '%s\n' "$primary"
    '';
  };

  # Prints the agent-state store for the repo of a realpath'ed workspace root, creating it and its
  # Backlog.md config if needed. Shared by claude-sandbox and the backlog wrapper.
  claude-agents-store = pkgs.writeShellApplication {
    name = "claude-agents-store";
    runtimeInputs = builtins.attrValues { inherit (pkgs) coreutils; };
    text = ''
      if [ $# -ne 1 ]; then
        echo "usage: claude-agents-store ROOT" >&2
        exit 2
      fi
      root="$1"

      # Key on the repo, not the workspace, so every workspace shares one agent-state store.
      agents_primary=$(${lib.getExe claude-primary-checkout} "$root")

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

      printf '%s\n' "$agents"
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
  # shared by every jj workspace of the repo the way the queue used to be. Inside the sandbox
  # ~/git/agent-state is absent and each repo's store is bound at its primary checkout's .agents,
  # so the cwd's repo picks the store there and CLAUDE_SANDBOX only serves outside any repo.
  backlog = pkgs.writeShellApplication {
    name = "backlog";
    runtimeInputs = builtins.attrValues {
      inherit (pkgs)
        coreutils
        git
        jq
        jujutsu
        ;
    };
    text = ''
      ws_root=$(jj workspace root 2>/dev/null || git rev-parse --show-toplevel 2>/dev/null || true)
      if [ -n "$ws_root" ]; then
        primary=$(${lib.getExe claude-primary-checkout} "$(realpath "$ws_root")")
        if [ -n "''${CLAUDE_SANDBOX-}" ]; then
          store="$primary/.agents"
        else
          store=$(${lib.getExe claude-agents-store} "$primary")
        fi
      elif [ -n "''${CLAUDE_SANDBOX-}" ]; then
        store="$CLAUDE_SANDBOX/.agents"
      else
        echo "backlog: not inside a jj or git workspace" >&2
        exit 1
      fi
      if [ -n "''${CLAUDE_SANDBOX-}" ] && [ ! -e "$store/backlog/config.yml" ]; then
        echo "backlog: no agent store at $store; only the sandbox's repos have one" >&2
        exit 1
      fi

      export BACKLOG_CWD="$store"
      # Prints the named sections of a task's Implementation Plan.
      if [ $# -eq 5 ] && [ "$1" = task ] && [ "$2" = view ] && [ "$4" = --plan-section ]; then
        ${lib.getExe pkgs.backlog-md} task view "$3" --json | jq -r '.task.implementationPlan // ""' |
          awk -v heading="$5" '
            /^```/ { fence = !fence }
            !fence && /^#+ / {
              level = index($0, " ")
              if (printing && level <= start) printing = 0
              if (substr($0, level + 1) == heading) { printing = 1; start = level; found = 1 }
            }
            printing
            END { exit !found }
          '
        exit
      fi
      # A Claude session's new task is assigned to it unless the call names assignees (`-a ""` leaves it unassigned).
      if [ $# -ge 2 ] && [ "$1" = task ] && [ "$2" = create ] && [ -n "''${CLAUDE_CODE_SESSION_ID-}" ]; then
        assigned=""
        for arg in "$@"; do
          case $arg in -a | --assignee | --assignee=*) assigned=1 ;; esac
        done
        [ -n "$assigned" ] || set -- "$@" -a "@$CLAUDE_CODE_SESSION_ID"
      fi
      # Backlog.md can append to a plan or notes but not to a description, so the wrapper adds that flag.
      if [ $# -ge 3 ] && [ "$1" = task ] && [ "$2" = edit ]; then
        id=$3
        shift 3
        rest=()
        appends=()
        while [ $# -gt 0 ]; do
          if [ "$1" = --append-description ] && [ $# -ge 2 ]; then
            appends+=("$2")
            shift 2
          else
            rest+=("$1")
            shift
          fi
        done
        if [ ''${#appends[@]} -gt 0 ]; then
          description=$(${lib.getExe pkgs.backlog-md} task view "$id" --json | jq -r '.task.description // ""')
          for text in "''${appends[@]}"; do
            description=''${description:+$description$'\n\n'}$text
          done
          rest=(-d "$description" "''${rest[@]}")
        fi
        set -- task edit "$id" "''${rest[@]}"
      fi
      exec ${lib.getExe pkgs.backlog-md} "$@"
    '';
  };

  # The repos, by their directory below ~/git, that the one sandbox holds; it refuses any other.
  hubRepos = [
    "config"
    "connect"
    "monatskonto"
    "nix-output-monitor"
    "nixpkgs"
    "protokoll"
  ];

  # pid 2 of the hub (bwrap's init is pid 1): the hub, and everything in it, ends when this exits.
  # A joined session's first process has its parent outside the hub, so it reads PPid 0 here, like
  # pid 1; whatever a session leaves behind is reparented to pid 1 and does not keep the hub up.
  hubHolder = pkgs.writeShellApplication {
    name = "claude-hub-holder";
    runtimeInputs = builtins.attrValues {
      inherit (pkgs)
        coreutils
        gnugrep
        ;
    };
    text = ''
      while sleep 10; do
        sessions=$(grep -lx 'PPid:[[:space:]]*0' /proc/[0-9]*/status 2>/dev/null | grep -cvx /proc/1/status || true)
        [ "$sessions" -gt 0 ] || exit 0
      done
    '';
  };

  claude-sandbox = pkgs.writeShellApplication {
    name = "claude-sandbox";
    runtimeInputs = builtins.attrValues {
      inherit (pkgs)
        bubblewrap
        coreutils
        git
        jq
        jujutsu
        util-linux
        ;
    };
    text = ''
      usage() {
        cat >&2 <<EOF
      usage: claude-sandbox [-C DIR] [COMMAND [ARGS...]]

      Run COMMAND (default: an interactive zsh) in the one shared sandbox. DIR, defaulting to the
      jj or git workspace root of the current directory, must be one of
      ${lib.concatStringsSep ", " hubRepos} below ~/git, or below one of them.
      The first call starts the sandbox, later calls join it, and it ends after its last command
      exits. If the repo has an .envrc, it is allowed inside the sandbox only and COMMAND runs in
      its direnv environment.
      The rest of \$HOME — ssh keys, gnupg, Maildir, keyrings, the password manager, every
      other repo — is not mounted. Commits made inside are unsigned; sign them on the host.
      The GitHub token from the password manager, if it can be read, is passed in as GH_TOKEN.
      EOF
      }

      root=""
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

      # The session is keyed on the repo dir even when started in one of its .workspaces, because
      # the agent store is mounted only there.
      repo_dir=""
      for repo in ${lib.escapeShellArgs hubRepos}; do
        case "$root/" in
          "$HOME/git/$repo/"*) repo_dir="$HOME/git/$repo" ;;
        esac
      done
      if [ -z "$repo_dir" ]; then
        echo "claude-sandbox: $root is in none of ${lib.concatStringsSep ", " hubRepos} below ~/git; refusing." >&2
        exit 1
      fi

      if GH_TOKEN=$(${lib.getExe config.programs.rbw.package} get github-claude-pat) &&
        [ -n "$GH_TOKEN" ]; then
        export GH_TOKEN
      else
        unset GH_TOKEN
        echo "claude-sandbox: could not read github-claude-pat from rbw, starting without GH_TOKEN" >&2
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
      # pipewire-0 is the microphone for /voice, which records via ALSA's pipewire plugin. Unlike
      # the clipboard it is bound as a socket, so a sandbox outliving a pipewire restart goes deaf.
      #
      # Anything the sandbox can write must never be read back by a tool running outside it:
      # a planted nvim plugin or direnv allow-entry would execute on the host. So editor and
      # direnv state get a copy instead of the real one, which also keeps them warm across
      # runs. The nix cache is the exception: it is the real one, because sharing it keeps
      # fetches and evaluation warm and the sandbox is a signal of boundaries, not a strict
      # one. Another exception is share-nvim/site, where home-manager installs lazy.nvim:
      # nvim cannot start without it, so it is bound back in read-only below.
      #
      # The sandbox must outlive the call that started it, so nothing ties it to its parent. Of its
      # processes only the holder keeps the alive fd open (bwrap closes the fds it inherits), so
      # alive.lock is held exactly as long as the sandbox lives.
      start_hub() {
        state="$HOME/.local/state/claude-sandbox/hub"
        mkdir -p "$HOME/.cache/nix" "$state/share-nvim" "$state/state-nvim" "$state/share-direnv" \
          "$state/cache-hie-bios" "$state/cache-ghcide"
        repo_binds=()
        for repo in ${lib.escapeShellArgs hubRepos}; do
          dir="$HOME/git/$repo"
          [ -d "$dir" ] || continue
          agents=$(${lib.getExe claude-agents-store} "$dir") || {
            echo "claude-sandbox: leaving out $dir, whose agent store cannot be resolved" >&2
            continue
          }
          # bwrap would create the mountpoint, but $dir is a real bind so it would land on disk
          # and look like an empty store from outside.
          mkdir -p "$dir/.agents"
          if [ ! -e "$dir/.agents/README" ]; then
            echo "Mountpoint. Inside claude-sandbox this is $agents; outside it is empty." \
              > "$dir/.agents/README"
          fi
          repo_binds+=(--bind "$dir" "$dir" --bind "$agents" "$dir/.agents")
        done
        rm -f "$hub/info"
        setsid -f bwrap \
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
          "''${repo_binds[@]}" \
          --unshare-cgroup \
          --unshare-ipc \
          --unshare-pid \
          --unshare-uts \
          --chdir / \
          --info-fd 3 \
          ${lib.getExe hubHolder} \
          3>"$hub/info" {start}>&- </dev/null >/dev/null 2>"$hub/log"
      }

      # Starters queue on start.lock; the sandbox holds alive.lock while it runs.
      hub="$runtime/claude-hub"
      mkdir -p "$hub"
      exec {start}>"$hub/start.lock"
      flock "$start"
      exec {alive}>"$hub/alive.lock"
      if flock -n "$alive"; then
        start_hub
      fi
      exec {alive}>&-
      # bwrap reports pid 1 before it has pivoted, mapped the uid and mounted everything; it forks
      # the holder only after that, so the holder is both the sign that the sandbox is ready and
      # the process to join.
      holder=""
      for _ in $(seq 100); do
        pid=$(jq -r '."child-pid" // empty' "$hub/info" 2>/dev/null || true)
        if [ -n "$pid" ]; then
          holder=$(cat "/proc/$pid/task/$pid/children" 2>/dev/null || true)
          holder=''${holder%% *}
          [ -z "$holder" ] || break
        fi
        sleep 0.1
      done
      exec {start}>&-
      if [ -z "$holder" ]; then
        echo "claude-sandbox: the shared sandbox did not start; see $hub/log" >&2
        exit 1
      fi
      if [ ! -d "/proc/$holder/root$chdir" ]; then
        echo "claude-sandbox: $chdir is not in the running sandbox, which started before it existed; it is mounted from the next start, once every session has ended." >&2
        exit 1
      fi

      # nsenter opens --wd on the host side, hence env -C. There is no --net: the sandbox shares
      # the host's network namespace, which its user namespace cannot enter.
      #
      # Unsetting WAYLAND_DISPLAY and DISPLAY is what keeps the shimmed wl-paste in play:
      # claude-code only reaches for wl-copy or for its own native clipboard code when it sees
      # one of them, and neither can work through a sandbox that has no compositor socket.
      #
      # ZDOTDIR normally comes from ~/.zshenv, a home-manager symlink that the tmpfs over $HOME
      # hides, and without it zsh reads no user config at all — no starship prompt, no aliases.
      status=0
      nsenter --target "$holder" --user --mount --pid --ipc --uts --cgroup --preserve-credentials --root -- \
        ${lib.getExe' pkgs.coreutils "env"} -C "$chdir" \
        -u DBUS_SESSION_BUS_ADDRESS -u DISPLAY -u GITHUB_TOKEN -u KITTY_LISTEN_ON -u SSH_AUTH_SOCK -u WAYLAND_DISPLAY \
        CLAUDE_SANDBOX="$repo_dir" CBM_ALLOWED_ROOT="$repo_dir" JJ_CONFIG=${jjConfig} ZDOTDIR="$HOME/.config/zsh" \
        ${lib.getExe sandboxInit} "$@" || status=$?
      # The last session can end, and the sandbox with it, between finding the holder and joining it.
      if [ "$status" -ne 0 ] && [ ! -e "/proc/$holder" ]; then
        echo "claude-sandbox: the shared sandbox has ended; run again to start a new one." >&2
      fi
      exit "$status"
    '';
  };
in
{
  # One sandbox for coding agents, shared by every session: the listed repos, ~/.claude and the
  # host's ~/.cache/nix are writable, the nix daemon is reachable so `nix build` and
  # `nix develop` work, and nothing else of $HOME exists inside.
  # Handing out the daemon socket is only safe because this user is not in nix.settings
  # trusted-users: an untrusted client cannot pass `--option sandbox false`, so it cannot get
  # the daemon to build a derivation that reads the parts of $HOME hidden here.
  home.packages = [
    claude-sandbox
    backlog
    (sandboxWrapper "vim-ai" (lib.getExe vim-ai))
    # programs.claude-code puts its own bin/claude in the same profile; hiPrio settles that
    # collision in favour of the wrapper.
    (lib.hiPrio (sandboxWrapper "claude" coordinator))
    (sandboxWrapper "claude-simple" claudeCode)
    (sandboxWrapper "claude-nocode" "${lib.getExe' pkgs.coreutils "env"} CLAUDE_CODE_EXPERIMENTAL_CODE_MODE=0 ${coordinator}")
  ];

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
