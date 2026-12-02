{
  config,
  lib,
  mylib,
  pkgs,
  ...
}:
let
  domain = config.myOptions.local.virtualHosts.grocy;
  clientId = "grocy";
  authHost = config.services.kanidm.server.settings.origin;
  proxyAddress = "127.0.0.1:4181";
  restartSec = 10;
in
{
  services = {
    grocy = {
      enable = true;
      hostName = domain;
      settings = {
        currency = "EUR";
        calendar.firstDayOfWeek = 1;
      };
      extraConfig = ''
        Setting('AUTH_CLASS', 'Grocy\Middleware\ReverseProxyAuthMiddleware');
        Setting('REVERSE_PROXY_AUTH_USE_ENV', true);
        Setting('FEATURE_FLAG_RECIPES', false);
        Setting('FEATURE_FLAG_CHORES', false);
        Setting('FEATURE_FLAG_TASKS', false);
        Setting('FEATURE_FLAG_BATTERIES', false);
        Setting('FEATURE_FLAG_EQUIPMENT', false);
        Setting('FEATURE_FLAG_CALENDAR', false);
      '';
    };
    kanidm.provision.systems.oauth2.${clientId} = {
      displayName = "Grocy";
      originUrl = "https://${domain}/oauth2/callback";
      originLanding = "https://${domain}/";
      preferShortUsername = true;
      scopeMaps.users = [
        "email"
        "openid"
        "profile"
      ];
    };
    nginx.virtualHosts.${domain} = {
      extraConfig = ''
        auth_request /oauth2/auth;
        auth_request_set $grocy_user $upstream_http_x_auth_request_preferred_username;
        auth_request_set $auth_cookie $upstream_http_set_cookie;
        add_header Set-Cookie $auth_cookie;
        error_page 401 = @oauth2_login;
      '';
      locations = {
        "^~ /oauth2/" = {
          proxyPass = "http://${proxyAddress}";
          extraConfig = ''
            auth_request off;
            proxy_set_header X-Auth-Request-Redirect $scheme://$host$request_uri;
          '';
        };
        "= /oauth2/auth" = {
          proxyPass = "http://${proxyAddress}";
          extraConfig = ''
            internal;
            auth_request off;
            set $grocy_api_key_request "";
            if ($http_grocy_api_key) {
              set $grocy_api_key_request "key";
            }
            if ($request_uri ~ ^/api/) {
              set $grocy_api_key_request "$grocy_api_key_request+api";
            }
            if ($grocy_api_key_request = "key+api") {
              return 202;
            }
            proxy_pass_request_body off;
            proxy_set_header Content-Length "";
          '';
        };
        "@oauth2_login" = {
          return = "307 https://${domain}/oauth2/start?rd=$scheme://$host$request_uri";
          extraConfig = "auth_request off;";
        };
        "~ \\.php$".extraConfig = "fastcgi_param REMOTE_USER $grocy_user;";
      };
    };
  };
  systemd.services.oauth2-proxy-grocy = {
    description = "OAuth2 Proxy for Grocy";
    wantedBy = [ "multi-user.target" ];
    after = [
      "kanidm.service"
      "nginx.service"
    ];
    serviceConfig = {
      ExecStart = "${lib.getExe pkgs.oauth2-proxy} ${
        lib.cli.toCommandLineShellGNU { } {
          provider = "oidc";
          client-id = clientId;
          client-secret-file = "%d/client-secret";
          oidc-issuer-url = "${authHost}/oauth2/openid/${clientId}";
          redirect-url = "https://${domain}/oauth2/callback";
          http-address = "http://${proxyAddress}";
          scope = "openid email profile";
          email-domain = "*";
          set-xauthrequest = true;
          cookie-secret-file = "%d/cookie-secret";
          cookie-expire = "720h";
          cookie-refresh = "14m";
          code-challenge-method = "S256";
          skip-provider-button = true;
          cookie-csrf-per-request = true;
          whitelist-domain = domain;
        }
      }";
      LoadCredential = [
        "client-secret:${config.age.secrets.grocy-oauth2-client-secret.path}"
        "cookie-secret:${config.age.secrets.grocy-oauth2-cookie-secret.path}"
      ];
      DynamicUser = true;
      Restart = "always";
      RestartSec = restartSec;
    };
    unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
  };
  environment.persistence.snapshoted.directories = [ "/var/lib/grocy" ];
}
