{
  programs.ssh = {
    enable = true;
    controlMaster = "auto";
    controlPersist = "10m";
    matchBlocks."console.heilmannsoftware.net".forwardAgent = true;
  };
}
