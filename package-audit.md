# Package Installation Audit

Generated: 2026-04-03

## Layer Structure

```
nixos/roles/all/         → system-wide packages (all machines)
nixos/roles/clients/     → client machine system packages
nixos/roles/metal/       → physical hardware system packages
nixos/roles/hephaistos/  → hephaistos-specific system packages

home-manager/roles/all/          → HM packages (all machines, maralorn user)
home-manager/roles/clients/      → HM packages (hephaistos + zeus)
home-manager/roles/metal/        → HM packages (athene + hephaistos + zeus)
home-manager/roles/laptops/      → HM packages (hephaistos only)
home-manager/roles/hephaistos/   → hephaistos-only HM packages
home-manager/roles/zeus/         → zeus-only HM packages
home-manager/roles/athene/       → athene-only HM packages
```

## Machine Role Assignments

| Machine | Home-Manager Roles | NixOS Roles |
|---|---|---|
| **athene** | `all`, `impermanent`, `metal`, `athene` | `all`, `athene`, `impermanent`, `servers`, `metal`, `new-sync` |
| **hephaistos** | `all`, `clients`, `impermanent`, `laptops`, `metal`, `hephaistos` | `all`, `hephaistos`, `clients`, `laptops`, `not-home`, `impermanent`, `beefs`, `metal`, `new-sync` |
| **hera** | `all`, `hera` | `all`, `hera`, `not-home`, `servers` |
| **zeus** | `all`, `clients`, `impermanent`, `metal`, `zeus` | `all`, `clients`, `zeus`, `impermanent`, `beefs`, `metal` |

---

## All Installation Locations

### NixOS System Packages (`environment.systemPackages`)

#### `nixos/roles/all/packages.nix` — ALL machines
`asciinema`, `bat`, `moreutils`, `bind`, `binutils`, `borgbackup`, `btop`,
`builders-configurator`, `compsize`, `curl`, `entr`, `bcachefs-tools`, `eza`,
`fd`, `file`, `fzf`, `gnumake`, `gnupg`, `nix-eval-jobs`, `nix-fast-build`,
`home-manager`, `htop`, `inotify-tools`, `jq`, `yj`, `libargon2`, `liboping`,
`lsof`, `mblaze`, `mediainfo`, `mkpasswd`, `ncdu`, `niv`, `nix-output-monitor`,
`nixos-rebuild-ng`, `nmap`, `ntfsprogs`, `parted`, `psmisc`, `pwgen`, `python3`,
`yazi`, `broot`, `nnn`, `rename`, `ripgrep`, `sd`, `socat`, `sshuttle`,
`sysbench`, `synadm`, `tcpdump`, `tmux`, `tree`, `unzip`, `vnstat`, `wget`,
`whois`, `wireguard-tools`, `python3Packages.qrcode`

#### `nixos/roles/all/admin-tools.nix` — ALL machines
`usbutils`, `pciutils`, `htop`, `pamtester`, `sqlite-interactive`, `nethogs`,
`programs.mtr`

#### `nixos/roles/all/version-control-tools.nix` — ALL machines
`git`, `tig`, `jujutsu`, `lazygit`, `mergiraf`

#### `nixos/roles/all/system-deploy-command.nix` — ALL machines
`pkgs.updateSystem` (custom Haskell script)

#### `nixos/roles/clients/wayland-compositor.nix` — hephaistos, zeus
`ddcutil`, `catppuccin-cursors.latteBlue`, `keyd`, `programs.niri`, `services.keyd`, `tuigreet`

#### `nixos/roles/athene/actions-runner.nix` — athene
Runner hostPackages: `archive-nix-path`, `bash`, `builders-configurator`,
`coreutils`, `curl`, `gawk`, `gitMinimal`, `gnused`, `jq`, `nix`, `nix-update`,
`nodejs`, `tea`, `openssh`, `wget`

#### `nixos/roles/metal/fonts.nix` — athene, hephaistos, zeus
`libertinus`, `material-icons`, `spleen`, `b612`, `noto-fonts`, `inter`,
`work-sans`, `nerd-fonts.jetbrains-mono`

---

### Home-Manager Packages

#### `home-manager/roles/all/default.nix` — ALL machines
`mpc`, `ncmpcpp`, `magic-wormhole`, `upterm`, `ledger`, `aqbanking`, `lynx`,
`mytmux` (custom script), `programs.nix-index`, `programs.home-manager`,
`programs.eza`, `programs.tmux`, `programs.htop`, `services.gpg-agent`

#### `home-manager/roles/all/small-dev-env.nix` — ALL machines
`nil`, `gh`, `nix-top`, `nixfmt`

#### `home-manager/roles/all/version-control.nix` — ALL machines
`jjui`, `jj-pre-push`, `jpr` (custom script), `programs.jujutsu`,
`programs.git`, `programs.delta`

#### `home-manager/roles/all/lazygit.nix` — ALL machines
`programs.lazygit`

#### `home-manager/roles/all/nvim.nix` — ALL machines
`programs.neovim` (with viAlias/vimAlias), `markdownlint-cli2`, `vim-ai` (custom script),
plus a large set of vim plugins (LazyVim, blink-cmp, copilot-lua, haskell-tools-nvim,
lean-nvim, nvim-treesitter, lualine, etc.)

#### `home-manager/roles/clients/tools.nix` — hephaistos, zeus
`copilot-language-server`, `delta`, `github-copilot-cli`, `glow`, `graphviz`,
`nix-diff`, `nixpkgs-review`, `parallel`, `starship`, `texliveMedium`,
`tinymist`, `typst`, `typstyle`, `poppler-utils`, `pdftk`

#### `home-manager/roles/clients/large-dev-env.nix` — hephaistos, zeus
`nodePackages.typescript-language-server`, `python3Packages.python-lsp-server`,
`rust-analyzer`, `taplo`, `texlab`, `lean`, `yaml-language-server`, `ltex-ls`,
`lua-language-server`, `stylua`, `go`, `gdb`, `statix`, `shfmt`, `astyle`,
`nodejs`, `tailwindcss`

#### `home-manager/roles/clients/haskell-env.nix` — hephaistos, zeus
`ghcWithPackages` (custom, with hoogle), `stack`, `ghcid`, `cabal-install`,
`cabal2nix`, `pandoc`, `hledger`, `hledger-ui`, `hledger-web`,
from `unstableHaskellPackages`: `haskell-language-server`, `ghc-debug-client`,
`eventlog2html`, `fourmolu`, `ghc-debug-brick`, `hlint`, `cabal-fmt`,
`threadscope`, `nix-derivation`; systemd `hoogle` service

#### `home-manager/roles/clients/desktop.nix` — hephaistos, zeus
`chromium`, `mumble`, `upower`, `speedtest-cli`, `acpi`, `feh`, `gimp`,
`imagemagick`, `libreoffice-fresh`, `xournalpp`, `musescore`, `handbrake`,
`papers`, `abcde`, `zbar`, `pdfpc`, `nautilus`, `zoom-us`, `filezilla`,
`deluge`, `vlc`, `esphome`, `esptool`, `lm_sensors`, `brillo`, `xwayland`,
`xdg-utils`, `libnotify`, `shotcut`, `audacity`, `wl-clipboard`, `chrysalis`,
`mic-check` (custom script), `xorg.xbacklight`

#### `home-manager/roles/clients/chat.nix` — hephaistos, zeus
`discord`, `signal-desktop`, `telegram-desktop`, `element-desktop`,
`rocketchat-desktop`, `weechat` (custom SSH tunnel script)

#### `home-manager/roles/clients/firefox.nix` — hephaistos, zeus
`firefoxpwa`, `programs.firefox`

#### `home-manager/roles/clients/vscode.nix` — hephaistos, zeus
`programs.vscode` with extensions: copilot-chat, pull-request-github,
github-actions, file-browser, markdownlint, gitlens, haskell, nix-ide,
language-haskell, magit, colorize, tinymist, prettier, markdown-preview,
errorlens, vscodevim, vspacecode, whichkey, markdown-all-in-one

#### `home-manager/roles/clients/niri.nix` — hephaistos, zeus
`xwayland-satellite`, `swaybg`, `wlr-randr`, `wlrctl`, `wlr-layout-ui`,
`wlr-which-key`, `wf-recorder`, custom scripts: `toggle-overlay`, `run-or-raise`

#### `home-manager/roles/clients/bitwarden.nix` — hephaistos, zeus
`programs.rbw`, `rbw-fzf`, `ssh-rbw-pubkey`, `ssh-rbw-privkey`,
`ssh-rbw-gen`, `ssh-rbw-add`, `unlock-keys` (custom scripts)

#### `home-manager/roles/clients/meld.nix` — hephaistos, zeus
`meld`, `diffedit3`, `kdiff3`

#### `home-manager/roles/clients/tinkering.nix` — hephaistos, zeus
`meld`, `gparted`, `httpie`, `tea`

#### `home-manager/roles/clients/eww.nix` — hephaistos, zeus
`programs.eww`, service PATH: `coreutils`, `jq`, `socat`, `bash`, `curl`,
`gitMinimal`, `lix`, `jaq`, `wlr-randr`, `ripgrep`, `eww`, `rbw`

#### `home-manager/roles/clients/copilot-cli.nix` — hephaistos, zeus
`mcp-nixos`

#### `home-manager/roles/clients/khal.nix` — hephaistos, zeus
`khal`

#### `home-manager/roles/clients/khard.nix` — hephaistos, zeus
`khard`

#### `home-manager/roles/clients/wine.nix` — hephaistos, zeus
`wineWowPackages.wayland`, `winetricks`, `cabextract`

#### `home-manager/roles/clients/minecraft.nix` — hephaistos, zeus
`prismlauncher`

#### `home-manager/roles/clients/research.nix` — hephaistos, zeus
`zotero`

#### `home-manager/roles/clients/rss-client.nix` — hephaistos, zeus
`newsboat`, `yt-dlp` (via scripts: `news`, `watchfeeds`, `download-and-watch`)

#### `home-manager/roles/clients/screenshots.nix` — hephaistos, zeus
`slurp`, `grim`, `screenshot` (custom script)

#### `home-manager/roles/clients/fuzzel.nix` — hephaistos, zeus
`fuzzel`

#### `home-manager/roles/clients/keyring.nix` — hephaistos, zeus
`seahorse`, `services.gnome-keyring`

#### `home-manager/roles/clients/mpd.nix` — hephaistos, zeus
`switch-mpd` (custom script), `services.mpdris2`

#### `home-manager/roles/clients/mpv.nix` — hephaistos, zeus
`programs.mpv` (with `mpvScripts.mpris`)

#### `home-manager/roles/clients/opencode.nix` — hephaistos, zeus
`programs.opencode`

#### `home-manager/roles/clients/terminal.nix` — hephaistos, zeus
`programs.kitty`

#### `home-manager/roles/metal/sound.nix` — athene, hephaistos, zeus
`pamixer`, `ncpamixer`, `pavucontrol`, `pulseaudio`, `playerctl`, `yt-dlp`,
`spotdl`, `ffmpeg`, `paprefs`

#### `home-manager/roles/metal/mail.nix` — athene, hephaistos, zeus
`programs.msmtp`, `programs.mbsync`, `programs.neomutt`, `programs.notmuch`,
`services.mbsync`, `services.imapnotify`, custom scripts: `quick-mail-sync`, `mail`

#### `home-manager/roles/metal/beets.nix` — athene, hephaistos, zeus
`beets` (with `ffmpeg`)

#### `home-manager/roles/metal/mpd.nix` — athene, hephaistos, zeus
`services.mpd`, `ncmpcpp`

#### `home-manager/roles/hephaistos/development.nix` — hephaistos
`awscli2`, `haskellPackages.nix-thunk`, `klog-time-tracker`, `remmina`,
`mdbtools`, custom scripts: `unpack`, `pack`, `configure-hs-repo`

#### `home-manager/roles/hephaistos/arbtt.nix` — hephaistos
`haskellPackages.arbtt`, `simple-http-server`, `my-arbtt-capture` (custom
Haskell script)

#### `home-manager/roles/zeus/steam.nix` — zeus
`gamemode`, `mangohud`

#### `home-manager/roles/zeus/heroic.nix` — zeus
`heroic`, `gogdl`

#### `home-manager/roles/zeus/factorio.nix` — zeus
`factorio-space-age`

#### `home-manager/roles/athene/mail2rss.nix` — athene
`mail2rss` (custom Haskell script)

#### `home-manager/roles/athene/sleep-nag.nix` — athene
`neosay`

#### `home-manager/roles/athene/vikunja-watch.nix` — athene
`vikunja-tools` (binary `vikunja-watch`)

---

## Redundancies Found

### 1. Version control tools installed at both NixOS and home-manager level

`nixos/roles/all/version-control-tools.nix` installs `git`, `jujutsu`, `lazygit`
as **system packages**, while home-manager also manages them:
- `home-manager/roles/all/version-control.nix` — `programs.git`, `programs.jujutsu`, `programs.delta`
- `home-manager/roles/all/lazygit.nix` — `programs.lazygit`

Since the HM `programs.*` options handle config as well as installation, the
NixOS-level installs of these are redundant. `tig` and `mergiraf` are only at
the NixOS level.

### 2. `htop` installed twice
- `nixos/roles/all/packages.nix` (system package)
- `nixos/roles/all/admin-tools.nix` (again as system package)
- `home-manager/roles/all/default.nix` (`programs.htop.enable`)

### 3. `eza` installed twice
- `nixos/roles/all/packages.nix` (system package)
- `home-manager/roles/all/default.nix` (`programs.eza.enable`)

### 4. `tmux` installed twice
- `nixos/roles/all/packages.nix` (system package)
- `home-manager/roles/all/default.nix` (`programs.tmux.enable`)

### 5. `starship` installed twice
- `nixos/roles/all/shell.nix` (system `programs.starship.enable`)
- `home-manager/roles/clients/tools.nix` (raw package, clients only)

### 6. `delta` installed twice (on clients)
- `home-manager/roles/all/version-control.nix` (`programs.delta.enable`, all machines)
- `home-manager/roles/clients/tools.nix` (raw package, clients only)

### 7. `meld` installed twice (on clients)
- `home-manager/roles/clients/meld.nix`
- `home-manager/roles/clients/tinkering.nix`

### 8. `ncmpcpp` installed twice (on metal)
- `home-manager/roles/all/default.nix`
- `home-manager/roles/metal/mpd.nix`

### 9. `swaybg` referenced in two places
- `home-manager/roles/clients/niri.nix` (in package list)
- `home-manager/roles/clients/wallpaper.nix` (in service ExecStart)

---

## Dev Tooling Spread

Programming/dev tooling is scattered across several files without clear
organizing principle:

| File | Scope | Contents |
|---|---|---|
| `hm/all/small-dev-env.nix` | all machines | `nil`, `gh`, `nix-top`, `nixfmt` |
| `hm/all/nvim.nix` | all machines | neovim + all LSP plugins |
| `hm/clients/large-dev-env.nix` | clients | TS/Python/Rust/Go/Lua/Lean/YAML/LaTeX LSPs, formatters |
| `hm/clients/haskell-env.nix` | clients | GHC, HLS, cabal, stack, hledger |
| `hm/clients/tools.nix` | clients | copilot, typst, pandoc-adjacent tools, texlive |
| `hm/clients/vscode.nix` | clients | VSCode + language extensions |

The name `small-dev-env` vs `large-dev-env` is opaque. The split seems to be
"runs on servers too" vs "clients only", but that's not obvious from the names.
`gh` and `nix-top` being universally installed on servers is questionable.

`tinymist` (Typst LSP) appears in `clients/tools.nix` — it arguably belongs
in `large-dev-env.nix` alongside the other LSPs.

---

## Suggested Improvements

1. **Deduplicate version-control system packages**: Remove `git`, `jujutsu`,
   `lazygit` from `nixos/roles/all/version-control-tools.nix` and rely solely
   on home-manager `programs.*` options. Keep `tig` and `mergiraf` at system
   level if needed system-wide, or move to HM too.

2. **Deduplicate `htop`, `eza`, `tmux`**: Remove from `nixos/roles/all/packages.nix`
   and manage purely via HM `programs.*` options (which already configure them).

3. **Fix `starship` double install**: Remove raw `starship` from
   `home-manager/roles/clients/tools.nix`.

4. **Fix `delta` double install**: Remove from `home-manager/roles/clients/tools.nix`
   (already covered by `programs.delta` in `all/version-control.nix`).

5. **Fix `meld` double install**: Remove from `home-manager/roles/clients/tinkering.nix`.

6. **Fix `ncmpcpp` double install**: Remove from `home-manager/roles/all/default.nix`
   (it belongs with MPD config in `metal/mpd.nix`).

7. **Rename dev env files**: `small-dev-env.nix` → `nix-dev-tools.nix`,
   clarify what belongs in each.

8. **Consider moving `tinymist` to `large-dev-env.nix`** alongside other LSPs.
