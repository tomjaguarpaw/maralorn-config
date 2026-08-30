{ pkgs }:
{
  syncthing.declarativeWith =
    hosts: path:
    let
      mkFolder = name: {
        path = "${path}/${name}";
        devices = hosts;
      };
      devices =
        pkgs.lib.mapAttrs (name: conf: conf // { addresses = [ "tcp://${name}.vpn.maralorn.de" ]; })
          {
            zeus.id = "5BUZIS5-ESTYAJO-IQQD7EA-O3VGONJ-E74OHUJ-ZSLF4JK-6HS3UHG-4CQ5OAO";
            pegasus.id = "KU4PMKZ-SERHQSU-IBAYPO4-NNBXS36-GCPWJ3I-7WXMSKT-IJSHEWI-PIJTAAC";
            hera.id = "TJHVUM6-RTB6V3D-JF4GIB2-TVDF2ST-5MTN6N2-ZDIWGF7-XZUCCFG-EQG5WA6";
            hephaistos.id = "M6QOG65-2VIL4IF-IP2IGHW-QAT7VSC-3V3244M-UQ7Y5A6-T2TJEAL-BP427QR";
            athene.id = "7EMUMTN-NQATI52-B67EUJP-DVB6OLE-KQSM5LJ-2HI3KX5-UJAKUTL-PAV6HQ3";
          };
    in
    {
      devices = pkgs.lib.getAttrs hosts devices;
      folders = {
        science = mkFolder "science";
        documents = mkFolder "documents";
        audio = mkFolder "audio";
        audiobooks = mkFolder "audiobooks";
        video = mkFolder "video";
        images = mkFolder "images";
        books = mkFolder "books";
        tmp = mkFolder "tmp";
      };
    };
}
