{
  services.pipewire.extraConfig = {
    pipewire-pulse."99-load-tcp-server"."pulse.cmd" = [
      {
        cmd = "load-module";
        args = "module-native-protocol-tcp";
      }
    ];
    pipewire."99-tv-and-speakers"."context.modules" = [
      {
        name = "libpipewire-module-combine-stream";
        args = {
          "node.name" = "tv_and_speakers";
          "node.description" = "TV + Anlage";
          "stream.rules" = [
            {
              matches = [
                { "node.name" = "alsa_output.usb-0d8c_C-Media_USB_Headphone_Set-00.analog-stereo"; }
                { "node.name" = "alsa_output.pci-0000_00_1f.3.hdmi-stereo"; }
              ];
              actions.create-stream = { };
            }
          ];
        };
      }
    ];
  };

  networking.firewall.allowedTCPPorts = [
    4713
    6600 # mpd
  ];
}
