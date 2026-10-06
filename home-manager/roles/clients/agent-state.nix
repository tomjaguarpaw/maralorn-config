{
  config,
  lib,
  pkgs,
  ...
}:
let
  # Keyed per repo by claude-sandbox.nix, whose binds all sit below this .git, so no agent can
  # reach the history of its own state.
  store = "${config.home.homeDirectory}/git/agent-state";

  # Must stay private: agent state quotes the repos it describes, including the secrets flake.
  remote = "forgejo@code.maralorn.de:maralorn/agent-state.git";

  snapshot = pkgs.writeShellApplication {
    name = "agent-state-snapshot";
    runtimeInputs = builtins.attrValues {
      inherit (pkgs)
        coreutils
        git
        openssh
        ;
    };
    text = ''
      if [ ! -e ${store}/.git ]; then
        git init -q -b main ${store}
      fi
      cd ${store}
      git remote get-url origin >/dev/null 2>&1 || git remote add origin ${remote}

      git add -A
      if ! git diff --cached --quiet; then
        git commit -q -m "snapshot $(date -Is)"
      fi

      # Not a failure: a laptop is offline most of the time and the local commit already protects
      # against an agent clobbering its own state.
      if ! git ls-remote origin >/dev/null 2>&1; then
        echo "remote unreachable; this snapshot is committed locally only" >&2
        exit 0
      fi

      # Never commit a conflict: a coordinator reads conflict markers back as backlog task content.
      if git ls-remote --heads origin main | grep -q .; then
        if ! git pull -q --rebase origin main; then
          git rebase --abort || true
          echo "rebase conflicted; resolve ${store} by hand" >&2
          exit 1
        fi
      fi
      git push -q --set-upstream origin main
    '';
  };
in
{
  systemd.user = {
    services.agent-state-snapshot = {
      Unit.Description = "commit and push the agent state store";
      Service = {
        Type = "oneshot";
        ExecStart = lib.getExe snapshot;
        # A user unit inherits nothing from home.sessionVariables.
        Environment = "SSH_AUTH_SOCK=%t/ssh-agent";
      };
    };

    timers.agent-state-snapshot = {
      Unit.Description = "snapshot the agent state store every 15 minutes";
      Timer = {
        OnBootSec = "5m";
        OnUnitActiveSec = "15m";
        Persistent = true;
      };
      Install.WantedBy = [ "timers.target" ];
    };
  };
}
