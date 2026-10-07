{
  pkgs,
  config,
  lib,
  ...
}:
let
  conf = {
    homeserverUrl = "https://matrix.maralorn.de";
    userID = "@marabot:maralorn.de";
    # neosay sends this command's stdout unstripped, and a trailing newline makes Go refuse the header.
    accessTokenCmd = "${lib.getExe' pkgs.coreutils "tr"} -d '\\n' < \"$CREDENTIALS_DIRECTORY/marabot-matrix-token\"";
    roomID = "!MOUlKTKyWKUMyHkUEd:maralorn.de";
  };
in
{
  systemd.services.sleep-nag = {
    description = "Sleep Nag";
    startAt = "22:30";
    # neosay exits if $HOME is unset, and systemd leaves it unset for a DynamicUser (whose home is /).
    environment.HOME = "/var/empty";
    serviceConfig = {
      Type = "oneshot";
      DynamicUser = true;
      LoadCredential = [ "marabot-matrix-token:${config.age.secrets."marabot-matrix-token".path}" ];
      ExecStart = pkgs.writeShellScript "sleep-nag" "echo Guten Abend. Es ist 22:30 Uhr. | ${lib.getExe pkgs.neosay} -config ${pkgs.writeText "config.json" (builtins.toJSON conf)}";
    };
  };
}
