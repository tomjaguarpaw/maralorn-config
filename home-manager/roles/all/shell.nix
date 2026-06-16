{ config, ... }:
{
  programs.zsh = {
    enable = true;
    dotDir = "${config.xdg.configHome}/zsh"; # New default since hm 26.05 (required by old stateVersion)
    historySubstringSearch = {
      enable = true;
      searchDownKey = [ "$terminfo[kcud1]" ];
      searchUpKey = [ "$terminfo[kcuu1]" ];
    };
    history = {
      path = "$HOME/.persist/.zsh_history";
      extended = true;
      expireDuplicatesFirst = true;
      save = 10000000;
      size = 10000000;
    };
  };
}
