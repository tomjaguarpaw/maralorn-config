{
  programs.ssh = {
    enable = true;
    settings = {
      "Host console.heilmannsoftware.net".forwardAgent = true;
      "Host mott.preview" = {
        HostName = "10.231.7.2";
        User = "mott";
        ProxyJump = "preview@preview.heilmannsoftware.net";
      };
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
