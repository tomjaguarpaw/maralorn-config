{ config, ... }:
let
  inherit (config.myOptions.global.vpnPeers) hera;
in
{
  users = {
    users.hera-nextcloud = {
      description = "hera's Nextcloud (SFTP external storage)";
      isSystemUser = true;
      group = "hera-nextcloud";
      extraGroups = [ "ott" ];
      openssh.authorizedKeys.keys =
        map (key: ''restrict,from="${hera.address},${hera.address6}" ${key}'')
          [
            "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAACAQDVcs6SRJFHx9j8wHafTQHB2lpi/a2is//XSOObGW5Ub9i2pUutyjRkr0dv5LuhSu6AoJ7MWjmtxeBwDFxWaquytY+VUXoo+qtNguSBsYPTHOSCqpygAkHmRw9pi9jT5cFaBSwLa8JsfWJc7mlwQoc1PJAF9YbAXo8CUI4kZCACzmz3hNxyP9RD9oQK2Lq+kfs5KqMNSU4F5kaFAKkhuM3BfzyhQpAYgbZndKYFyLSnNeof3a//3r9SrFhDU0ZfUGt4o87VRVIWp6wjI8+ixuyD7EOfkMJZ9Y3dEa/2A9uxngyyU+d+lRrhW2sI4X374OzKD3aBBW7Dmdja7toPaimABs1n8k5wV8EyW3+WTLxSgdnAJUg/LFyL4hZQq+riOZ7j93LMRuQgkN5AImFVFcCyvRYp9FRWV0RfIyyG+r0i+MZG+vvHsldmKAcdsst4NrWvu1mK1uShEdY6o61BPd5Xup66ntiuuVg3PKOpu0ltcIzLvy78QbFi9U8M1Oz8G3dcz1+mCQwXrf2k1u/vgws1UaCxYSb7AB/7cnL3lwCwyQ/SgfLb5UD5cR6ue9gurBmRA+iREOW/Na/tg2/mEm1DUmCprUfCURvOkp5oHrm07xJwZdwiwUYTAtoTBmN1MvWGPPlEgc27hT18XKGZ+5CsfkMMFuhOzSEYEx3+3tpRWw== hera-nextcloud-maralorn"
            "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAACAQCij8MuGhzPrBIhutctghGpH/t+nctOM4P/S95jEBhHSpgHAsbxI9GC1Z2ICIb9O5sKiyfRtS9vdEZXsCYouzFTgr04gIk3GYmMGzlcuY1Qp2/n4yd5sw9NuO0XhakuG7PxCLe8HxLR+2Faio42iQeMgf2rNN/CTK1DuWWP5T8umr8Pz6mUaETUkCBUYvg3u4dzp17UEISUM0oPgxKW6tlD1H6C4UCpaYXVubVfWLZnjUc86+r1ozhgsFZgPWzuWShMS9Nx9u6ZSSSTV3qjGYvPHjRpsbv6gTV3R9Sy3n46DSEZvIQmx1J6rSqggkutzte3Qh1wmJwzVmrfFa5HqgaufyD5Ykgsc6f2f3kpTkwcziLxFC2ZUcCOFgr1sNaN595FtP9QezZ5A5GFrWsGzsxxESV9nxrWaje9h+7gfZhZFYkOLn/4ditN47eAAA1jR1mR8/fi5pJ0ZEuP67rrornrEceyQGDbrekmj+Ip9UAWLu0I4ioruWla1TeHk3jCZ9EcNJH8Dhm9Fu/tqtkS/RKz5210SvD7AUsN+p9ziVyxHLRKBr/dn0U7X8fm2tnN3TZWMU6yn5xFurTWOyBjfsWu9wZnQ1dTiJnRFTwV6u/PzEBJvRzboG7FNGvoDjrr4RfO5YI1eoSRZveSt/BcAkIFg8rP5iRFJSLroGlzD86FCQ== hera-nextcloud-eskarina"
            "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAACAQCaGX9SSR2m3da70YBz5cttptoXFk1VcFCyLX6rE5JTTD7am2cINBVev2IM8JFqNUkMAmvjvZ07xdO33FiwZiRgcnz1QNfOG9dP/HmeXSNOTpVblyKoytMvyeDuKquh1Swc0Ie3DCiRJIAkMF5DkiCaiqwQaNuBy1/0W078ceoj+WkhcrDQL7dwRK0hDSiYrT6AZyV/JjyVyD2SVYcj9GNciPuSkOXgbaJn53TafYTvNOjfBgvY5so1vzXcLaX64NDP4fSiK7XQCSX33G7PBpzuRNd9CyxKH6X1jniAdahOi2FSyQMYef6b9djlaFM2wn8BiRGAlEhtxkqX2/mKZQzFkI0q+Yz3glu/wVAAQpasV+q2gp4qwdZqBPmvaujguZ5FO/vq6DLj1gN8+5FYxaOuG3sBugiYsPIUGsDGKj2SAJbttjVPleCqK9ieFTtOJ/mZPkFUlXGsJF7HOZ/I6eRY/TCjeTurQmezyaTnnbfuEb2VffEA/uCVy/l01Kpcx0rYkw311Cq+en5qEFFwbezQwUCdtGkLosxAP7xn+KYTKm5fD50IZiiAM50B+O0i42kDu0hj/gmmVuL3sX1BwKPm4Fg8GsMhWizpoQVaRtQ1+JMyVqf7wDpxMyHYpnmOjgpMi3I1p/patGGRMTke48tGEPXwUvhvXebE0XJ4bYd9Lw== hera-nextcloud-ott"
          ];
    };
    groups.hera-nextcloud = { };
  };

  fileSystems = {
    "/srv/hera-nextcloud/maralorn" = {
      device = "/disk/persist/media/maralorn";
      fsType = "fuse.bindfs";
      options = [
        "map=maralorn/hera-nextcloud:@users/@hera-nextcloud"
        "nofail"
      ];
    };
    "/srv/hera-nextcloud/eskarina" = {
      device = "/disk/persist/media/eskarina";
      fsType = "fuse.bindfs";
      options = [
        "map=eskarina/hera-nextcloud:@users/@hera-nextcloud"
        "nofail"
      ];
    };
    "/srv/hera-nextcloud/ott" = {
      device = "/disk/persist/media/ott";
      fsType = "none";
      options = [
        "bind"
        "nofail"
      ];
    };
  };

  systemd.tmpfiles.rules = [ "d /srv/hera-nextcloud 0750 root hera-nextcloud - -" ];

  services.openssh.extraConfig = ''
    Match User hera-nextcloud
      PasswordAuthentication no
      KbdInteractiveAuthentication no
      ChrootDirectory /srv/hera-nextcloud
      ForceCommand internal-sftp -d /
      AllowTcpForwarding no
      AllowStreamLocalForwarding no
      AllowAgentForwarding no
      X11Forwarding no
      PermitTTY no
      PermitTunnel no
  '';
}
