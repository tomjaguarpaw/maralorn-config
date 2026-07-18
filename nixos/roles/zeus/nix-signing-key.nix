{ config, ... }:
{
  nix.settings.secret-key-files = [
    config.age.secrets.zeus-nix-signing-private-key.path
  ];
}
