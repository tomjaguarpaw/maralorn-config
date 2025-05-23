{
  services = {
    pipewire = {
      enable = true;
      alsa = {
        enable = true;
        support32Bit = true;
      };
      pulse.enable = true;
    };
    pulseaudio = {
      tcp.enable = true;
      zeroconf.discovery.enable = true;
    };
  };

  users.extraUsers.maralorn.extraGroups = [ "jackaudio" ];
}
