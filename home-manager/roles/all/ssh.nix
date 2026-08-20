{
  programs.ssh = {
    enable = true;
    settings = {
      "Host console.heilmannsoftware.net".forwardAgent = true;
      "Match host *.connect.*.heilmannsoftware.net" = {
        User = "mott";
      };
      "Match host *" = {
        controlMaster = "auto";
        controlPersist = "10m";
      };
    };
    enableDefaultConfig = false;
  };
}
