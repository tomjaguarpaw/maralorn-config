{
  config,
  pkgs,
  lib,
  ...
}:
{
  services.renovate = {
    enable = true;
    credentials = {
      RENOVATE_TOKEN = config.age.secrets."renovate-bot/forgejo_token".path;
      GITHUB_COM_TOKEN = config.age.secrets."nixpkgs-bot/github_token".path;
      SSH_KEY = config.age.secrets."renovate-bot/forgejo_ssh_key".path;
    };
    runtimePackages = [
      pkgs.openssh
      config.nix.package
    ];
    settings = {
      endpoint = "https://code.maralorn.de";
      platform = "gitea";
      autodiscover = true;
      gitAuthor = "Renovate Bot <marabot@maralorn.de>";
      onboardingConfig.extends = [ "local>maralorn/renovate-presets" ];
      gitUrl = "ssh";
      hostRules = [
        {
          hostType = "gitea";
          matchHost = "https://code.maralorn.de";
          allowInternal = true;
        }
      ];

      # recommendations from https://github.com/NuschtOS/nixos-modules/blob/main/modules/renovate.nix
      cachePrivatePackages = true;
      configMigration = true;
      persistRepoData = true;
      repositoryCache = "enabled";
    };
    schedule = "hourly";
  };
  environment.persistence.unsnapshoted.directories = [
    "/var/lib/private/renovate"
    "/var/cache/private/renovate"
  ];
  systemd.tmpfiles.settings.fix-var-cache-private."/disk/volatile/var/cache/private".d.mode = "0700";
  programs.ssh.extraConfig = lib.mkBefore ''
    Match localuser renovate
      IdentityFile /run/credentials/renovate.service/SECRET-SSH_KEY
  '';
}
