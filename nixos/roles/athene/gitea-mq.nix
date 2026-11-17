{ config, ... }:
let
  externalHost = config.myOptions.local.virtualHosts."mq";
  port = 8089;
in
{
  services = {
    gitea-mq = {
      enable = true;
      listenAddr = ":${toString port}";
      giteaUrl = "https://code.maralorn.de";
      giteaTokenFile = config.age.secrets."gitea-mq/gitea_token".path;
      webhookSecretFile = config.age.secrets."gitea-mq/webhook_secret".path;
      # Tag a repo with the "merge-queue" topic in its Forgejo settings to enroll it.
      topic = "merge-queue";
      externalUrl = "https://${externalHost}";
      # This option makes sure, that when no branch protection is configuring required checks a check called disable-fallback is required.
      requiredChecks = [ "disable-fallback" ];
      batchMax = 4;
      github = {
        appId = 5803488;
        privateKeyFile = config.age.secrets."gitea-mq/github_private_key".path;
        webhookSecretFile = config.age.secrets."gitea-mq/webhook_secret".path;
      };
    };

    postgresql = {
      ensureDatabases = [ "gitea-mq" ];
      ensureUsers = [
        {
          name = "gitea-mq";
          ensureDBOwnership = true;
        }
      ];
    };

    nginx.virtualHosts.${externalHost}.locations."/".proxyPass = "http://127.0.0.1:${toString port}";
  };
}
