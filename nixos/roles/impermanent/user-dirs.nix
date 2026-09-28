{
  environment.persistence = {
    snapshoted.users.maralorn = {
      directories = [
        ".aqbanking" # Save user login
        ".arbtt"
        ".aws" # Save user login
        ".cabal/store" # Save user login
        ".cache/rbw" # Save user login
        ".cache/opencode" # Saves available models from providers
        ".calendars" # Cache synced calendars
        ".claude" # Sessions and login state (see CLAUDE_CONFIG_DIR)
        ".config/.copilot" # GitHub Copilot CLI configuration
        ".config/Code"
        ".config/Element" # Save user login
        ".config/Mumble" # Save known servers
        ".config/Nextcloud" # Save user login
        ".config/Signal" # Save user login
        ".config/discord" # Save user login
        ".config/gh" # Save user login
        ".config/heroic" # Save user login
        ".config/klog"
        ".config/mozilla/firefox"
        ".config/remmina" # RDP Client
        ".config/tea" # Save user login
        ".config/jj/repos" # Save repo states
        ".config/teamviewer" # Save user login
        ".config/github-copilot" # Save login state for copilot-language-server
        ".contacts" # Cache synced addressbook
        ".gnupg"
        ".local/share/Emote" # To avoid first-start popup on every reboot for pkgs.emote
        ".local/share/Mumble"
        ".local/share/PrismLauncher"
        ".local/share/Steam"
        ".local/share/TelegramDesktop"
        ".local/share/direnv"
        ".local/share/keyrings"
        ".local/share/khal"
        ".local/share/mpd"
        ".local/share/newsboat"
        ".local/share/nvim"
        ".local/share/remmina" # RDP Client
        ".local/share/opencode" # Save user login and session state for OpenCode
        ".local/share/forgejo-cli"
        ".local/state/opencode" # Save model selection state for OpenCode
        ".local/state/.copilot" # GitHub Copilot CLI state
        ".local/state/mpv" # To save watch later
        ".minecraft"
        ".pi" # Pi sessions, project-trust decisions and auth state
        ".ssh"
        ".steam"
        ".task"
        ".vdirsyncer"
        ".vscode"
        ".weechat"
        ".wine"
        ".zoom"
        ".zotero/zotero"
        "Games"
        "Maildir"
        "git"
        "media"
      ];
      files = [
        ".chpwd-recent-dirs"
      ];
    };
    unsnapshoted.users = {
      root.directories = [
        ".cache/nix"
      ];
      maralorn.directories = [
        "Videos"
        ".cache/nix"
        ".cache/hie-bios"
        ".cache/ghcide"
        ".cache/monatskonto"
        ".local/state/claude-sandbox" # Per-workspace nix, nvim, direnv, HLS and code-index state of claude-sandbox
        ".local/state/nix-output-monitor"
        ".local/state/wireplumber" # For volume levels
        ".config/chromium" # Save state for connect app
      ];
    };
  };
}
