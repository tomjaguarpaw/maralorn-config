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
  mailAddress = "habitica@maralorn.de";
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
      image = "docker.io/awinterstein/habitica-server:5.48.7";
      environment = {
        NODE_DB_URI = "mongodb://127.0.0.1:27017/habitica?replicaSet=rs";
        BASE_URL = "https://${domain}";
        # The first account to register becomes admin. Set this to "true"
        # once that has happened.
        INVITE_ONLY = "true";
        # habitica hardcodes `secure: false` on the nodemailer transport, so
        # it can only do STARTTLS and not hera’s implicit TLS on 465. Handing
        # mail in unauthenticated on port 25 instead means delivery is
        # limited to hera’s own domains, which is enough for the accounts
        # this instance has.
        EMAIL_SERVER_URL = "hera.maralorn.de";
        EMAIL_SERVER_PORT = "25";
        ADMIN_EMAIL = mailAddress;
      };
      # Share the host network namespace so the server reaches mongod on the
      # loopback address it binds. In exchange it listens on the host’s
      # 0.0.0.0:${toString port} rather than just 127.0.0.1, which the firewall
      # keeps off every external interface.
      extraOptions = [ "--network=host" ];
    };
  };

  # The upstream images run mongodb in a container too, but every official
  # mongodb ≥5.0 binary needs AVX and athene’s Celeron N4500 has none, so those
  # die with SIGILL. nixpkgs builds mongodb from source and already drops
  # `-march=sandybridge` here, because `stdenv.hostPlatform.avxSupport` is
  # false. That build is unfree (SSPL) and therefore uncached, but athene farms
  # it out to the remote builders in /etc/nix/machines.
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
    # Ownership has to be spelled out: the mongodb module only runs its
    # `install -d -m0700 -o mongodb` when the dbpath does not exist yet, and
    # the bind mount means it always does, so mongod would otherwise find a
    # root owned directory it cannot write to.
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
