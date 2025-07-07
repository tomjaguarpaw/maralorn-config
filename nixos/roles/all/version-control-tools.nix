{ pkgs, ... }:
{
  environment.systemPackages = builtins.attrValues {
    inherit (pkgs)
      git
      tig
      jujutsu
      lazygit
      mergiraf
      ;
  };
  programs.git.config.init.defaultBranch = "main";
}
