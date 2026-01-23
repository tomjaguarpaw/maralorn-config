{ lib, ... }:
{
  home.activation = {
    cleanLazygitConfigFile = lib.hm.dag.entryBefore [ "checkLinkTargets" ] ''
      rm -f ~/.config/lazygit/config.yml
    '';
    fixLazygitConfigFile = lib.hm.dag.entryAfter [ "onFilesChange" ] ''
      cp ~/.config/lazygit/config.yml ~/.config/lazygit/config.yml.cp
      mv ~/.config/lazygit/config.yml.cp ~/.config/lazygit/config.yml
      chmod +w ~/.config/lazygit/config.yml
    '';
  };
  programs.lazygit = {
    enable = true;
    settings = {
      notARepository = "quit";
      disableStartupPopups = true;
      skipDiscardChangeWarning = true;
      gui = {
        nerdFontsVersion = "3";
        showBranchCommitHash = true;
      };
      git.autoFetch = false; # No unsupervised ssh usage please.
      customCommands = [
        {
          key = "s";
          command = "git sync";
          context = "global";
          output = "terminal";
        }
        {
          key = "s";
          command = "git sync";
          context = "files";
          output = "terminal";
        }
      ];
    };
  };
}
