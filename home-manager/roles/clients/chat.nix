{ pkgs, ... }:
{
  home.packages = builtins.attrValues {
    inherit (pkgs)
      discord
      signal-desktop
      telegram-desktop
      element-desktop
      rocketchat-desktop
      ;
    weechat = pkgs.writeShellScriptBin "weechat" "ssh -t athene 'TMUX_TMPDIR=/run/user/1000 tmux -L weechat attach'";
  };
  xdg.configFile."Element/config.json".text = builtins.toJSON { showLabsSettings = true; };
}
