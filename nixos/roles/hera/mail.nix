{
  pkgs,
  config,
  lib,
  ...
}:
let
  fqdn = "hera.maralorn.de";
  certPath = "/var/lib/acme/${fqdn}";
  nonMailboxDomains = [ "lists.maralorn.de" ];
  inherit (config.myOptions.global) publicHosts;
  inherit (config.myOptions.local) virtualHosts;
  rspamd-address = "[::1]:11334";
in
{

  services = {
    nginx.virtualHosts.${virtualHosts.rspamd}.locations."/" = {
      proxyPass = "http://${rspamd-address}";
      proxyWebsockets = true;
    };
    prometheus.exporters = {
      postfix = {
        enable = true;
        systemd.enable = true;
        showqPath = "/var/lib/postfix/queue/public/showq";
        user = "postfix";
      };
    };
    rspamd = {
      workers = {
        controller = {
          bindSockets = [ rspamd-address ];
          extraConfig = ''
            secure_ip = "::1/128 127.0.0.1/32";
          '';
        };
        normal = { };
      };
      locals = {
        "multimap.conf".text =
          let
            allow-ip = builtins.toFile "allow-ip.map" "";
            allow-host = builtins.toFile "allow-host.map" ''
              discourse.cloud
              haskell.org
              github.com
              sit-mainz.info # Bistum Mainz
            '';
            msgid-rcpt = builtins.toFile "msgid-rcpt.map" ''
              /^[0-9a-f]{8}\.[0-9]{1,8}@maralorn\.de$/i
              /^[0-9a-f]{8}(-[0-9a-f]{4}){3}-[0-9a-f]{12}@maralorn\.de$/i
            '';
          in
          ''
            # local.d/multimap.conf
            # allow lists
            LOCAL_AL_IP {
              type = "ip"; # matches IP of the host that performed message handoff (against radix map)
              map = "${allow-ip}";
              group = "local_al_ip";
              score = -4;
              description = "Submitting IP listed in local allow list";
            }
            LOCAL_AL_HOST {
              type = "hostname"; # matches reverse DNS name of the host that performed message handoff
              filter = "tld" ; # matches eSLD (effective second level domain - a second-level domain or something that’s effectively so like example.com or example.za.org)
              score = -4;
              map = "${allow-host}";
              description = "Submitting host RDNS listed in local allow list";
            }
            # block lists
            LOCAL_BL_RCPT_MSGID {
              type = "rcpt";
              filter = "email:addr";
              regexp = true;
              map = "${msgid-rcpt}";
              score = 10;
              description = "Recipient is a harvested Message-ID";
            }
          '';
      };
    };
    postfix = {
      virtual = lib.mkForce (pkgs.privateValue "mail/virtual-regex");
      virtualMapType = "regexp";
      settings.main = {
        mynetworks = [
          "[::1]/128"
          "127.0.0.1/32"
        ];

        # Allow TLSv1 because we need to be able to receive mail from legacy servers.
        smtpd_tls_protocols = lib.mkForce "TLSv1.3, TLSv1.2, TLSv1.1, TLSv1, !SSLv2, !SSLv3";
        virtual_mailbox_domains = lib.mkForce (
          builtins.toFile "vhosts" (
            lib.concatStringsSep "\n" (
              builtins.filter (x: !builtins.elem x nonMailboxDomains) config.mailserver.domains
            )
          )
        );
        smtp_bind_address = publicHosts.hera.A;
        smtp_bind_address6 = publicHosts.hera.AAAA;
      };
    };
  };
  mailserver = {
    dkim.keyDirectory = "/var/lib/opendkim/keys";
    enable = true;
    localDnsResolver = false; # Use unbound instead.
    openFirewall = true;
    enableImapSsl = true;
    enableManageSieve = true;
    inherit fqdn;
    rewriteMessageId = true;
    domains = [
      "maralorn.de"
      "choreutes.de"
      "lists.maralorn.de"
    ];
    accounts = pkgs.privateValue "mail/users";
    hierarchySeparator = "/";
    x509 = {
      certificateFile = "${certPath}/fullchain.pem";
      privateKeyFile = "${certPath}/key.pem";
    };
    #policydSPFExtraConfig = ''
    #  Mail_From_reject = False
    #  HELO_Whitelist = hosteurope.de
    #  skip_addresses = 127.0.0.0/8,::ffff:127.0.0.0/104,::1,130.83.0.0/16
    #'';
    stateVersion = 5;
  };
}
