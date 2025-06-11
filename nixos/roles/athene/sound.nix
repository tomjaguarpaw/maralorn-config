{
  services.pipewire.extraConfig.pipewire-pulse."99-load-tcp-server"."pulse.cmd" = [
    {
      cmd = "load-module";
      args = "module-native-protocol-tcp";
    }
  ];

  networking.firewall.allowedTCPPorts = [
    4713
    6600 # mpd
  ];
}
