{ config, ... }:
let
  lnk = config.lib.file.mkOutOfStoreSymlink;
in
{
  home.file = {
    ".volatile".source = lnk "/disk/volatile${config.home.homeDirectory}";
    ".persist".source = lnk "/disk/persist${config.home.homeDirectory}";
    logs.source = lnk "${config.home.homeDirectory}/media/documents/aktuell/it/logs";
    documents.source = lnk "${config.home.homeDirectory}/media/documents/aktuell";
    "2025".source =
      lnk "${config.home.homeDirectory}/media/kasse/30702 Darmstadt/01 Buchungebelege/2025";
    "2026".source =
      lnk "${config.home.homeDirectory}/media/kasse/30702 Darmstadt/01 Buchungebelege/2026";
    "eingang".source = lnk "${config.home.homeDirectory}/media/eingang";
  };
}
