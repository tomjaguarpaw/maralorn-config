# Read by maralorn's home-manager units via the literal /run/agenix/<name> path
# (mail.nix, status-script, vikunja-tools), so they must be owned by maralorn.
{
  age.secrets = {
    mail-password.owner = "maralorn";
    heilmann-mail-password.owner = "maralorn";
    home-assistant-token.owner = "maralorn";
    github-read-workflow-token.owner = "maralorn";
    vikunja-token.owner = "maralorn";
    "habitica/api_token".owner = "maralorn";
  };
}
