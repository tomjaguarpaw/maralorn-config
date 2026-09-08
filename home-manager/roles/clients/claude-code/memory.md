# Sandbox

Every agent here runs inside a bubblewrap sandbox whose only writable real path is the workspace
root: the rest of `$HOME` is a tmpfs, so other repos, `~/.ssh` and most of `~/.config` simply do not
exist. Anything written outside the workspace — `/tmp` and the scratchpad included — is invisible to
the user and gone when the sandbox exits, so a file meant for them belongs in the workspace. The nix
daemon is reachable, so `nix build` and `nix develop` work; there is no ssh agent, so commits are
unsigned and the user signs them on the host.

# Tooling

Default to these; grep is the fallback.

- Symbols (definition/references/hover): `LSP` — ToolSearch it first, it is deferred.
  Exception: Nix, where `nil` lacks both, so grep.
- New repo: `index_repository` once (nothing auto-indexes), then answer "where is X" and
  "what calls X" from codebase-memory's graph.
