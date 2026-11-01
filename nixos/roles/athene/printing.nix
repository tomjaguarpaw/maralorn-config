{ mylib, ... }:
{
  hardware.printers = {
    ensureDefaultPrinter = "Klio";
    ensurePrinters = [
      {
        name = "Klio";
        location = "Maltes Arbeitszimmer";
        description = "Klio (Brother MFC-L3750CDW)";
        deviceUri = "ipp://klio.fritz.box";
        model = "everywhere";
        ppdOptions.Duplex = "DuplexNoTumble";
      }
    ];
  };
  networking.firewall = {
    allowedTCPPorts = [ 21 ]; # ftp for scanner
    # also ftp
    allowedTCPPortRanges = [
      {
        from = 51000;
        to = 51999;
      }
    ];
  };

  services = {
    printing = {
      stateless = true;
      enable = true;
      allowFrom = [ "all" ];
      listenAddresses = [ "[::]:631" ];
      extraConf = "ServerAlias *";
      defaultShared = true;
      openFirewall = true;
    };
    vsftpd = {
      extraConfig = ''
        pasv_enable=Yes
        pasv_min_port=51000
        pasv_max_port=51999
      '';
      enable = true;
      anonymousUploadEnable = true;
      anonymousUser = true;
      anonymousUserHome = "/tmp/scans";
      anonymousUserNoPassword = true;
      anonymousUmask = "000";
      writeEnable = true;
    };
  };

  # Ensure printer configuration waits for network and DNS
  systemd.services.ensure-printers =
    let
      restartSec = 60;
    in
    {
      after = [ "network-online.target" ];
      wants = [ "network-online.target" ];
      # Then it still fails because of DNS, so we restart it …
      serviceConfig = {
        Restart = "on-failure";
        RestartSec = restartSec;
      };
      unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
    };
}
