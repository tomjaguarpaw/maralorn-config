{
  config,
  lib,
  mylib,
  ...
}:
let
  domain = config.myOptions.local.virtualHosts."habitica";
  port = 3000;
  restartSec = 10;
  inherit (config.services.mongodb) dbpath;
  mailAddress = "noreply@habitica.maralorn.de";
  mongosh = lib.getExe config.services.mongodb.mongoshPackage;
in
{
  # Habitica is a large node/vue monorepo, so we run the upstream image of the
  # self-hosting fork https://github.com/awinterstein/habitica instead of
  # packaging it. It has no OIDC support, so it is not hooked up to kanidm:
  # accounts are local, the first one to register becomes admin.
  virtualisation.oci-containers = {
    backend = "podman";
    containers.habitica = {
      image = "docker.io/awinterstein/habitica-server:5.50.6";
      environment = {
        NODE_DB_URI = "mongodb://127.0.0.1:27017/habitica?replicaSet=rs";
        BASE_URL = "https://${domain}";
        INVITE_ONLY = "true";
        # habitica hardcodes `secure: false` on the nodemailer transport, so
        # it can only do STARTTLS and not hera’s implicit TLS on 465. hera has
        # no submission service on 587 either, but its port 25 offers
        # `AUTH PLAIN LOGIN` once STARTTLS is up, and `smtpd_relay_restrictions`
        # lets an authenticated sender relay anywhere.
        EMAIL_SERVER_URL = "hera.maralorn.de";
        EMAIL_SERVER_PORT = "25";
        EMAIL_SERVER_AUTH_USER = mailAddress;
        ADMIN_EMAIL = mailAddress;
      };
      # The password can only reach the container as an
      # environment variable, so the secret holds a full
      # `EMAIL_SERVER_AUTH_PASSWORD=…` line rather than the bare value.
      environmentFiles = [ config.age.secrets."habitica-mail-password".path ];
      extraOptions = [ "--network=host" ];
    };
  };

  services.mongodb = {
    enable = true;
    # habitica uses transactions, which mongodb only offers on a replica set.
    replSetName = "rs";
  };

  systemd.services = {
    # Bring up the single node replica set. This is idempotent and so can run
    # on every start, unlike the module’s `initialScript`, which fires once and
    # would leave a half-initialised set unrepaired. The member is pinned to
    # the loopback address mongod actually binds, because the default
    # announces the machine hostname instead.
    mongodb.postStart = ''
      ${mongosh} --quiet --eval 'try { rs.status() } catch (err) { rs.initiate({ _id: "rs", members: [ { _id: 0, host: "127.0.0.1:27017" } ] }) }'
    '';
    podman-habitica = {
      after = [ "mongodb.service" ];
      requires = [ "mongodb.service" ];
      serviceConfig.RestartSec = restartSec;
      unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
    };
  };

  services.nginx.virtualHosts.${domain}.locations."/" = {
    proxyPass = "http://localhost:${toString port}";
    proxyWebsockets = true;
    extraConfig = ''
      proxy_set_header Host $host;
      proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
      proxy_set_header X-Real-IP $remote_addr;
      proxy_set_header X-Scheme $scheme;
      proxy_set_header X-Forwarded-Proto $scheme;
      proxy_redirect off;
    '';
  };

  environment.persistence = {
    snapshoted.directories = [
      {
        directory = dbpath;
        user = "mongodb";
        group = "mongodb";
        mode = "0700";
      }
    ];
    unsnapshoted.directories = [ "/var/lib/containers" ];
  };
}
