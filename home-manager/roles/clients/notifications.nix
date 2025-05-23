{ config, ... }:
{
  status-script.env = [ config.services.mako.package ];
  services.mako = {
    enable = true;
    settings = {
      "mode=default".invisible = 1;
      "mode=show".invisible = 0;
      anchor = "top-right";
      border-radius = 5;
      border-size = 0;
      font = "B612";
    };
  };
}
