{
  pkgs,
  config,
  lib,
  ...
}:
let
  habitica = pkgs.privateValue {
    userId = "";
    groupId = "";
    matrixRoom = "";
    userNames = { };
    todos = [ ];
  } "habitica";
  configFile = builtins.toFile "config.json" (
    builtins.toJSON {
      server = "https://matrix.maralorn.de";
      room = habitica.matrixRoom;
      inherit (habitica)
        userId
        groupId
        userNames
        todos
        ;
    }
  );
in
{
  systemd = {
    services.habitica-todos = {
      description = "Create recurring Habitica group todos";
      # Fires daily; the executable decides which todos get created today.
      startAt = "18:00";
      serviceConfig = {
        Type = "oneshot";
        DynamicUser = true;
        LoadCredential = [
          "habitica_token:${config.age.secrets."habitica/api_token".path}"
          "matrix_token:${config.age.secrets."marabot-matrix-token".path}"
        ];
        TimeoutStartSec = "5min";
        ExecStart = "${lib.getExe' pkgs.habitica "habitica-todos"} ${configFile}";
      };
    };
    timers.habitica-todos.timerConfig.Persistent = true;
  };
}
