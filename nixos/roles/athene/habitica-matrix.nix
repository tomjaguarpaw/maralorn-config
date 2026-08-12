{
  pkgs,
  config,
  lib,
  mylib,
  ...
}:
let
  restartSec = 15;
  port = 3797;
  habitica = pkgs.privateValue {
    groupId = "";
    matrixRoom = "";
    userNames = { };
  } "habitica";
  configFile = builtins.toFile "config.json" (
    builtins.toJSON {
      inherit port;
      server = "https://matrix.maralorn.de";
      room = habitica.matrixRoom;
      inherit (habitica) groupId userNames;
    }
  );
in
{
  services.nginx.virtualHosts.${
    config.myOptions.local.virtualHosts."habitica-hook"
  }.locations."/".proxyPass =
    "http://127.0.0.1:${toString port}";

  systemd.services.habitica-matrix = {
    wantedBy = [ "multi-user.target" ];
    description = "Habitica webhook to Matrix bridge";
    serviceConfig = {
      LoadCredential = [ "matrix_token:${config.age.secrets."marabot-matrix-token".path}" ];
      ExecStart = "${lib.getExe' pkgs.habitica "habitica-webhook-receiver"} ${configFile}";
      Restart = "always";
      RestartSec = restartSec;
      DynamicUser = true;
    };
    unitConfig.StartLimitIntervalSec = mylib.startLimitIntervalSec { inherit restartSec; };
  };
}
