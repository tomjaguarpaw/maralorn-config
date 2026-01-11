{ config, ... }:
{
  nix.settings.secret-key-files = [
    config.age.secrets.hephaistos-nix-signing-private-key.path
  ];
}
