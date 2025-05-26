{ config, ... }:
{
  services.matrix-alertmanager = {
    enable = true;
    homeserverUrl = "https://matrix.maralorn.de";
    matrixRooms = [
      {
        receivers = [ "alerts" ];
        roomId = "!negVsngnYOmXYCLKiO:maralorn.de";
      }
    ];
    port = 4051;
    matrixUser = "@marabot:maralorn.de";
    secretFile = config.age.secrets.matrix-alertmanager-webhook.path;
    tokenFile = config.age.secrets.marabot-matrix-token.path;
  };
}
