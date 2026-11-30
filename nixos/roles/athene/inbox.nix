{
  config,
  lib,
  mylib,
  pkgs,
  ...
}:
let
  domain = config.myOptions.local.virtualHosts.inbox;
  clientId = "inbox";
  authHost = config.services.kanidm.server.settings.origin;
  port = 3798;
  restartSec = 10;
  manifest = builtins.toFile "app.webmanifest" (
    builtins.toJSON {
      name = "Inbox";
      short_name = "Inbox";
      start_url = "/";
      display = "standalone";
      theme_color = "#000000";
      background_color = "#000000";
      icons =
        map
          (size: {
            src = "/icons/${toString size}.png";
            sizes = "${toString size}x${toString size}";
            type = "image/png";
            purpose = "any maskable";
          })
          [
            192
            512
          ];
    }
  );
  webapp = pkgs.runCommand "inbox-webapp" { nativeBuildInputs = [ pkgs.librsvg ]; } ''
    mkdir -p $out/icons
    cp ${manifest} $out/app.webmanifest
    for size in 192 512; do
      rsvg-convert -w $size -h $size ${./inbox-icon.svg} -o $out/icons/$size.png
    done
  '';
  googleFonts = pkgs.google-fonts.override {
    fonts = [
      "Oxanium"
      "Saira"
    ];
  };
in
{
  systemd.services = {
    inbox = {
      wantedBy = [ "multi-user.target" ];
      description = "inbox";
      environment.HABITICA_USER_ID = (pkgs.privateValue "habitica").userId;
      serviceConfig = {
        User = "maralorn";
        ExecStart = "${lib.getExe pkgs.inbox} ${toString port}";
        Restart = "always";
        RestartSec = restartSec;
      };
      unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
    };
    oauth2-proxy = {
      after = [
        "kanidm.service"
        "nginx.service"
      ];
      serviceConfig.RestartSec = restartSec;
      unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
    };
  };
  services = {
    kanidm.provision = {
      groups.maralorn-only.members = [ "maralorn" ];
      systems.oauth2.${clientId} = {
        displayName = "Inbox";
        originUrl = "https://${domain}/oauth2/callback";
        originLanding = "https://${domain}/";
        scopeMaps.maralorn-only = [
          "openid"
          "email"
        ];
      };
    };
    oauth2-proxy = {
      enable = true;
      provider = "oidc";
      clientID = clientId;
      clientSecretFile = config.age.secrets.inbox-oauth2-client-secret.path;
      oidcIssuerUrl = "${authHost}/oauth2/openid/${clientId}";
      redirectURL = "https://${domain}/oauth2/callback";
      scope = "openid email";
      email.domains = [ "*" ];
      cookie = {
        secretFile = config.age.secrets.inbox-oauth2-cookie-secret.path;
        expire = "720h";
        refresh = "14m";
      };
      extraConfig = {
        code-challenge-method = "S256";
        skip-provider-button = true;
        cookie-csrf-per-request = true;
        whitelist-domain = domain;
      };
      nginx = {
        inherit domain;
        virtualHosts.${domain} = { };
      };
    };
    nginx = {
      virtualHosts.${domain}.locations = {
        "/".proxyPass = "http://127.0.0.1:${toString port}";
        "= /events" = {
          proxyPass = "http://127.0.0.1:${toString port}";
          extraConfig = ''
            proxy_buffering off;
            auth_request_set $auth_cookie $upstream_http_set_cookie;
            add_header Set-Cookie $auth_cookie;
          '';
        };
        "= /app.webmanifest" = {
          root = webapp;
          extraConfig = "auth_request off;";
        };
        "/icons/" = {
          root = webapp;
          extraConfig = "auth_request off;";
        };
        "/fonts/" = {
          alias = "${pkgs.b612}/share/fonts/truetype/";
          extraConfig = "auth_request off;";
        };
        "/fonts/google/" = {
          alias = "${googleFonts}/share/fonts/truetype/";
          extraConfig = "auth_request off;";
        };
      };
    };
  };
}
