{ config, lib, ... }:
{
  services = {
    syncthing = {
      enable = true;
      group = "users";
      user = "maralorn";
      dataDir = "/home/maralorn/media";
      openDefaultPorts = true;
      settings = {
        devices = lib.filterAttrs (name: _: name != config.networking.hostName) (
          lib.mapAttrs (name: conf: conf // { addresses = [ "tcp://${name}.vpn.maralorn.de" ]; }) {
            apollo.id = "BOTTTGS-QQUHWAK-IFBT3T2-HGHHUZ7-QHRZXC7-JC42VT7-67ZOJBE-WHDWEQX";
            zeus.id = "5BUZIS5-ESTYAJO-IQQD7EA-O3VGONJ-E74OHUJ-ZSLF4JK-6HS3UHG-4CQ5OAO";
            pegasus.id = "KU4PMKZ-SERHQSU-IBAYPO4-NNBXS36-GCPWJ3I-7WXMSKT-IJSHEWI-PIJTAAC";
            hera.id = "TJHVUM6-RTB6V3D-JF4GIB2-TVDF2ST-5MTN6N2-ZDIWGF7-XZUCCFG-EQG5WA6";
            hephaistos.id = "M6QOG65-2VIL4IF-IP2IGHW-QAT7VSC-3V3244M-UQ7Y5A6-T2TJEAL-BP427QR";
            athene.id = "7EMUMTN-NQATI52-B67EUJP-DVB6OLE-KQSM5LJ-2HI3KX5-UJAKUTL-PAV6HQ3";
          }
        );
        folders =
          lib.genAttrs
            [
              "science"
              "documents"
              "audio"
              "audiobooks"
              "video"
              "images"
              "books"
              "tmp"
            ]
            (name: {
              path = "${config.services.syncthing.dataDir}/${name}";
              devices = builtins.attrNames config.services.syncthing.settings.devices;
            });
      };
    };
    nginx.virtualHosts.${
      config.myOptions.local.virtualHosts."syncthing-${config.networking.hostName}"
    }.locations."/".proxyPass =
      "http://127.0.0.1:8384";
  };
}
