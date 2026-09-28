{
  programs.yazi = {
    enable = true;
    shellWrapperName = "y"; # New default since hm 26.05 (required by old stateVersion)
    vfs.services.athene = {
      type = "sftp";
      host = "athene";
      user = "maralorn";
      port = 22;
    };
  };
}
