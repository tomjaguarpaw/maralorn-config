{ pkgs, ... }:
{
  home.packages = [ pkgs.khard ];
  xdg.configFile."khard/khard.conf".text = ''
    [addressbooks]
    [[Kontakte]]
    path = ~/.contacts/nextcloud/Kontakte
    [[Ott]]
    path = ~/.contacts/nextcloud/Ott
    [[HS]]
    path = ~/.contacts/google/HS

    [general]
    debug = no
    default_action = list
  '';
}
