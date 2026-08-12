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
    weeklyTodos = [ ];
  } "habitica";
  configFile = builtins.toFile "config.json" (
    builtins.toJSON { inherit (habitica) userId groupId weeklyTodos; }
  );
in
{
  systemd = {
    services.habitica-weekly-todos = {
      description = "Create weekly Habitica group todos";
      startAt = "Mon 06:00";
      serviceConfig = {
        Type = "oneshot";
        DynamicUser = true;
        LoadCredential = [ "habitica_token:${config.age.secrets."habitica/api_token".path}" ];
        ExecStart = "${lib.getExe' pkgs.habitica "habitica-weekly-todos"} ${configFile}";
      };
    };
    timers.habitica-weekly-todos.timerConfig.Persistent = true;
  };
}
