{
  programs.ssh = {
    enable = true;
    matchBlocks."console.heilmannsoftware.net".forwardAgent = true;
    matchBlocks."*" = {
      controlMaster = "auto";
      controlPersist = "10m";
    };
    enableDefaultConfig = false;
  };
}
