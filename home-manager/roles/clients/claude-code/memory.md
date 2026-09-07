# Tooling

Default to these; grep is the fallback.

- Symbols (definition/references/hover): `LSP` — ToolSearch it first, it is deferred.
  Exception: Nix, where `nil` lacks both, so grep.
- New repo: `index_repository` once (nothing auto-indexes), then answer "where is X" and
  "what calls X" from codebase-memory's graph.
