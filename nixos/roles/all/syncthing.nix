{ config, lib, ... }:
let
  inherit (config.networking) hostName;
  inherit (config.myOptions.local) syncthing;
  inherit (lib) mkOption types;

  deviceIds = {
    athene = "7EMUMTN-NQATI52-B67EUJP-DVB6OLE-KQSM5LJ-2HI3KX5-UJAKUTL-PAV6HQ3";
    hephaistos = "M6QOG65-2VIL4IF-IP2IGHW-QAT7VSC-3V3244M-UQ7Y5A6-T2TJEAL-BP427QR";
    kalliope = "6HOHQUZ-4LPRYH3-GGR3SYD-5YMTA3H-5IG5WU5-FYMGGL7-4454HAI-YQR45Q3";
    pegasus = "KU4PMKZ-SERHQSU-IBAYPO4-NNBXS36-GCPWJ3I-7WXMSKT-IJSHEWI-PIJTAAC";
    zeus = "5BUZIS5-ESTYAJO-IQQD7EA-O3VGONJ-E74OHUJ-ZSLF4JK-6HS3UHG-4CQ5OAO";
  };

  hosts = [
    "athene"
    "hephaistos"
    "zeus"
  ];
  phones = [ "pegasus" ];
  readers = [ "kalliope" ];
  everywhere = hosts ++ phones ++ readers;

  # Which devices carry which folder. Everything else follows: a host configures exactly the
  # folders it is listed in, and offers each of them to the other devices listed there.
  membership = {
    audio = hosts ++ phones;
    books = hosts ++ readers;
    documents = hosts;
    gamesaves = [
      "zeus"
      "athene"
    ];
    images = hosts;
    noten = everywhere;
    science = hosts;
    seedvault = [
      "pegasus"
      "athene"
    ];
    tmp = hosts ++ phones;
    video = hosts;
  };

  myFolders = lib.filterAttrs (_: members: lib.elem hostName members) membership;
  myPeers = lib.remove hostName (lib.unique (lib.concatLists (lib.attrValues myFolders)));

  uiAlias = config.myOptions.local.virtualHosts."syncthing-${hostName}" or null;
in
{
  options.myOptions.local.syncthing = {
    root = mkOption {
      type = types.path;
      description = "parent directory of the synced folders on this host";
    };
    versioning = mkOption {
      type = types.nullOr types.attrs;
      default = null;
      description = "versioning applied to every folder on this host, null to keep none";
    };
  };

  config.services = {
    syncthing = {
      enable = myFolders != { };
      user = "maralorn";
      group = lib.mkDefault "users";
      openDefaultPorts = true;
      settings = {
        devices = lib.genAttrs myPeers (name: {
          id = deviceIds.${name};
          addresses = if lib.elem name hosts then [ "tcp://${name}.vpn.maralorn.de" ] else [ "dynamic" ];
        });
        folders = lib.mapAttrs (name: members: {
          path = "${syncthing.root}/${name}";
          devices = lib.remove hostName members;
          inherit (syncthing) versioning;
        }) myFolders;
      };
    };
    nginx.virtualHosts = lib.optionalAttrs (uiAlias != null) {
      ${uiAlias}.locations."/" = {
        proxyPass = "http://127.0.0.1:8384";
        recommendedProxySettings = false;
        extraConfig = "proxy_set_header Host $proxy_host;";
      };
    };
  };
}
