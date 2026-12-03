{
  pkgs,
  lib,
  config,
  ...
}:
let
  homeAssistantDir = "/disk/persist/home-assistant";
  switchContexts =
    lib.filter (context: !context.followsWorkMode)
      (builtins.fromJSON config.home-manager.users.maralorn.xdg.configFile."task-matrix.json".text)
      .contexts;
in
{
  systemd.tmpfiles.rules = [ "d ${homeAssistantDir} - - - - -" ];

  services = {
    avahi.enable = true;
    home-assistant = {
      enable = true;
      configDir = homeAssistantDir;
      customLovelaceModules = [ pkgs.home-assistant-custom-lovelace-modules.rmv-card ];
      # ESPHome nodes of the previous flat (esphome/devices/<suffix>.yaml): suffix, board + sensor, room
      #   670dcb  D1 mini + BME280  Schlafzimmer (swapped with 671af9, was in Küche)
      #   670a54  D1 mini + SCD41   Wohnzimmer
      #   670dbe  D1 mini + BME280  Bad
      #   671af9  D1 mini + BME280  Küche (swapped with 670dcb, was in Schlafzimmer)
      extraComponents = [
        "esphome"
        "openweathermap"
        "ipp"
        "brother"
        "dwd_weather_warnings"
      ];
      config = {
        prometheus.requires_auth = false;
        default_config = { };
        homeassistant = pkgs.privateValue "homeassistant-home";
        frontend.themes.ourdefault.modes.dark.primary-color = "#858EFF";
        input_boolean = lib.listToAttrs (
          map (
            context: lib.nameValuePair "kontext_${context.key}" { name = "Kontext ${context.name}"; }
          ) switchContexts
        );
        input_select = {
          working = {
            name = "Arbeitsmodus";
            icon = "mdi:briefcase-outline";
            options = [
              "Urlaub"
              "Verfügbar"
              "Arbeitend"
            ];
          };
        };
        automation = [
          {
            alias = "Set theme at startup'";
            trigger = {
              platform = "homeassistant";
              event = "start";
            };
            action = {
              service = "frontend.set_theme";
              data.name = "ourdefault";
            };
          }
          {
            alias = "Protokoll reminder";
            trigger = {
              platform = "time_pattern";
              minutes = 0;
            };
            action = {
              service = "notify.mobile_app_pegasus";
              data = {
                message = "Protokoll";
                data = {
                  tag = "protokoll";
                  sticky = true;
                  channel = "Protokoll";
                  importance = "low";
                };
              };
            };
          }
        ];
        recorder = { };
        zha = {
          device_config = {
            "00:12:4b:00:24:c0:ff:52-1".type = "switch"; # Lüftung Bad
            "00:12:4b:00:24:c1:00:45-1".type = "switch"; # Blaue Lichterkette Wohnzimmer
            "00:12:4b:00:24:c1:00:1b-1".type = "switch"; # Luftentfeuchter Schlafzimmer
            "00:12:4b:00:24:c1:00:05-1".type = "switch"; # Lichterkette Fernseher Wohnzimmer
            "00:12:4b:00:24:c0:ff:16-1".type = "switch"; # Lichterkette Schrank Wohnzimmer
            "00:12:4b:00:24:c0:ff:a8-1".type = "switch"; # Lichterkette Schlafzimmer
            "00:12:4b:00:24:c0:ff:ad-1".type = "switch"; # Weihnachtsstern Schlafzimmer
          };
        };
        sensor = [
          {
            platform = "rmvtransport";
            next_departure = [ { station = "3024515"; } ];
          }
        ];
        http = {
          use_x_forwarded_for = true;
          trusted_proxies = [ "::1" ];
        };
        prometheus = {
          namespace = "hass";
        };
      };
      lovelaceConfig =
        let
          summarystack = {
            type = "vertical-stack";
            cards = [
              {
                type = "entities";
                title = "Übersicht";
                entities = [
                  {
                    entity = "input_select.working";
                  }
                ]
                ++ map (context: { entity = "input_boolean.kontext_${context.key}"; }) switchContexts;
              }
            ];
          };
          envstack = {
            type = "vertical-stack";
            cards = [
              {
                type = "picture";
                image = "https://www.dwd.de/DWD/wetter/radar/radfilm_hes_akt.gif";
              }
              {
                type = "weather-forecast";
                forecast_type = "hourly";
                entity = "weather.openweathermap_darmstadt_hourly";
              }
              {
                type = "weather-forecast";
                show_current = false;
                forecast_type = "daily";
                entity = "weather.openweathermap_darmstadt_daily";
              }
              {
                type = "custom:rmv-card";
                entity = "sensor.darmstadt_pallaswiesenstrasse";
              }
            ];
          };
        in
        {
          views = [
            # panels don’t support badges
            {
              icon = "mdi:view-compact-outline";
              cards = [ summarystack ];
            }
            {
              icon = "mdi:city";
              cards = [ envstack ];
            }
          ];
        };
    };
    nginx.virtualHosts.${config.myOptions.local.virtualHosts.home} = {
      serverAliases = [ "home.local.maralorn.de" ];
      extraConfig = "proxy_buffering off;";
      locations = {
        "/" = {
          proxyPass = "http://[::1]:8123";
          proxyWebsockets = true;
        };
        "/custom/".alias = "/run/hass/";
      };
    };
  };
}
