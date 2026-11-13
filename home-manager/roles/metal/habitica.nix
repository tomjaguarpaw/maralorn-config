{ pkgs, ... }:
{
  # The token is a runtime agenix secret; the user id is private but not secret, so it rides
  # in the session rather than in a second encrypted file.
  home.sessionVariables.HABITICA_USER_ID = (pkgs.privateValue "habitica").userId;
}
