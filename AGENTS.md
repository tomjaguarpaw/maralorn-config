This is my nixos config repository. It configures multiple machines. The hostnames are the filenames in nixos/machines.

Agents should ask for clarification/ask which of multiple options to choose
whenever multiple interpretations/options make sense.

This repo is hosted on my self-hosted forgejo code.maralorn.de not on github.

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

## Working with Nix

Build a machine's full system (slow; use as a final check, not the inner loop):

```
nix build .\#nixosConfigurations.<hostname>.config.system.build.toplevel
```

CI (`.forgejo/workflows/test.yaml`) evaluates `ci.nix` and builds every machine
plus `check-pre-commit`.

**Generated files — do not hand-edit:** `packages/*/default.nix` and
`hardware-configuration.nix` are generated (cabal2nix runs as a pre-commit hook).
They're in the `generated_nix_files` exclude list. Edit the `.cabal` file instead
and let cabal2nix regenerate the `default.nix`.

### Common Nix patterns

Use `lib.getExe` to get the path to an executable from a package:

- Documentation: <https://nixos.org/manual/nixpkgs/stable/#function-library-lib.meta.getExe>
- Example: `lib.getExe pkgs.mpls` instead of `"${pkgs.mpls}/bin/mpls"`

Avoid `with pkgs;` by using the `inherit` syntax with `builtins.attrValues`:

```nix
home.packages = builtins.attrValues { inherit (pkgs) meld diffedit3 kdiff3; };
```

This provides better error messages and LSP support compared to `with` expressions.

## Version control

This repo is colocated with **jj (jujutsu)** — use `jj` commands (`jj status`,
`jj log`, `jj diff`, `jj new`, etc.) rather than `git` for inspecting and
committing. Bookmarks (not git branches) track work; `main` is the trunk.

## Linting

Lint and format **all languages** (Haskell, Nix, shell, …) by running the
pre-commit hooks directly:

```
pre-commit run --hook-stage pre-push -a
```

This is the authoritative check for any change — run it before claiming a change
is done. The hooks (configured in `flake-module.nix`) are: hlint, nixfmt,
cabal2nix, nil, deadnix, statix, fourmolu, shellcheck, cabal-gild. They normally
fire on `git push`; CI runs the same set as `check-pre-commit`.
