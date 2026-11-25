My NixOS config repository; it configures several machines, one per file in `nixos/machines`. It is
hosted on my self-hosted forgejo, code.maralorn.de, not on GitHub.

When several interpretations or options make sense, ask which one to take.

## Repository layout

- `flake.nix` / `flake-module.nix` — flake-parts entrypoint. `mylib` helpers
  (`flattenAttrs`, `nixFromDirs`) live here.
- `nixos/machines/<host>/` — per-machine NixOS config. Hosts: `athene`,
  `hephaistos`, `hera`, `zeus`.
- `nixos/roles/` and `home-manager/roles/` — layered config keyed by machine and
  category (`all`, `clients`, `metal`, `laptops`, `servers`, plus per-host dirs).
- `packages/` — Haskell projects plus `packages/flake-module.nix`, which wires
  them into the flake.
- `nixpkgs/` — nixpkgs overlay glue.

## Generated files — do not hand-edit

`packages/*/default.nix` and `hardware-configuration.nix` are generated (cabal2nix
runs as a pre-commit hook). They're in the `generated_nix_files` exclude list. Edit
the `.cabal` file instead and let cabal2nix regenerate the `default.nix`.

## Version control

Colocated with **jj (jujutsu)**: inspect and commit with `jj` (`jj status`, `jj log`, `jj diff`,
`jj new`, …), not `git`. Bookmarks, not git branches, track work; `main` is the trunk.
