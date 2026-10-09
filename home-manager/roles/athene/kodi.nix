{ pkgs, ... }:
let
  applianceSettings =
    pkgs.writeTextFile {
      name = "kodi-appliance-settings";
      destination = "/share/kodi/system/settings/appliance.xml";
      text = ''
        <?xml version="1.0" encoding="utf-8" ?>
        <settings version="1">
          <section id="services">
            <category id="control">
              <group id="1">
                <setting id="services.webserver"><default>true</default></setting>
                <setting id="services.webserverport"><default>8081</default></setting>
                <setting id="services.webserverauthentication"><default>false</default></setting>
              </group>
              <group id="2">
                <setting id="services.esenabled"><default>true</default></setting>
                <setting id="services.esallinterfaces"><default>true</default></setting>
              </group>
            </category>
          </section>
          <section id="system">
            <category id="display">
              <group id="1">
                <setting id="videoscreen.screenmode"><default>0192001080060.00000pstd</default></setting>
              </group>
            </category>
          </section>
        </settings>
      '';
    }
    // {
      kodiAddonFor = pkgs.kodi-gbm;
    };
in
{
  programs.kodi = {
    enable = true;
    package = pkgs.kodi-gbm.withPackages (_: [ applianceSettings ]);
    settings.jsonrpc.tcpport = "9091";
    sources = {
      video = {
        default = "";
        source = [
          {
            name = "Video";
            path = "/disk/persist/video/";
            allowsharing = "true";
          }
        ];
      };
      music = {
        default = "";
        source = [
          {
            name = "Musik";
            path = "/disk/persist/media/maralorn/audio/";
            allowsharing = "true";
          }
        ];
      };
      pictures = {
        default = "";
        source = [
          {
            name = "Bilder";
            path = "/disk/persist/media/ott/Bilder/";
            allowsharing = "true";
          }
        ];
      };
    };
  };
}
