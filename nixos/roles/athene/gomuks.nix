{ config, ... }:
{
  environment.persistence = {
    snapshoted.users.maralorn.directories = [
      ".config/gomuks"
      ".local/share/gomuks"
    ];
    unsnapshoted.users.maralorn.directories = [
      ".cache/gomuks"
      ".local/state/gomuks"
    ];
  };

  services.nginx.virtualHosts.${config.myOptions.local.virtualHosts.gomuks}.locations."/" = {
    proxyPass = "http://localhost:29325";
    proxyWebsockets = true;
    extraConfig = "proxy_set_header Host $host;";
  };
}
