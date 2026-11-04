{ osConfig, pkgs, ... }:
{
  xdg.configFile."day-plan.json".text = builtins.toJSON {
    folder = "${osConfig.myOptions.local.syncthing.root}/documents/Tagesplan";
    habiticaUserId = (pkgs.privateValue "habitica").userId;
  };
}
