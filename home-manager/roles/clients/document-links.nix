{ config, ... }:
let
  lnk = config.lib.file.mkOutOfStoreSymlink;
in
{
  home.file = {
    "2025".source =
      lnk "${config.home.homeDirectory}/media/kasse/30702 Darmstadt/01 Buchungebelege/2025";
    "2026".source =
      lnk "${config.home.homeDirectory}/media/kasse/30702 Darmstadt/01 Buchungebelege/2026";
    "eingang".source = lnk "${config.home.homeDirectory}/media/eingang";
  };
}
