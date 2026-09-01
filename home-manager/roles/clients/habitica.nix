{ pkgs, ... }:
{
  # The token is a runtime agenix secret; the user id is private but not secret, so it rides
  # in the unit rather than in a second encrypted file. Merges with the PATH definition in
  # status-script.nix because Service.Environment is a list option.
  systemd.user.services.status-script.Service.Environment = [
    "HABITICA_USER_ID=${(pkgs.privateValue { userId = ""; } "habitica").userId}"
  ];
}
