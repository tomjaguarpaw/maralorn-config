{ config, ... }:
let
  lnk = config.lib.file.mkOutOfStoreSymlink;
  gamesaves = "${config.home.homeDirectory}/media/gamesaves";
in
{
  home.file = {
    ".factorio".source = lnk "${gamesaves}/factorio";
    ".local/share/PrismLauncher/instances".source = lnk "${gamesaves}/minecraft";
    "Games/SteamLibrary/steamapps/compatdata/1086940/pfx/drive_c/users/steamuser/AppData/Local/Larian Studios".source =
      lnk "${gamesaves}/baldurs-gate-3";
    "Games/Heroic/Prefixes/default/The Witcher 3 Wild Hunt - Complete Edition/drive_c/users/maralorn/Documents/The Witcher 3/gamesaves".source =
      lnk "${gamesaves}/witcher3";
    "Games/SteamLibrary/steamapps/compatdata/1920780/pfx/drive_c/users/steamuser/AppData/Local/Chorus/Saved/SaveGames".source =
      lnk "${gamesaves}/stray-gods";
  };
}
