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
- `packages/` — Haskell projects (see below) plus `packages/flake-module.nix`,
  which wires them into the flake.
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

## Working with Haskell (packages/)

Packages: `bluefin-reflex`, `builders-configurator`, `merge-bot`, `nixpkgs-bot`,
`rssfeeds`, `status-script`, `vikunja-tools`. These are personal projects under
active development — treat them all as live.

**Verifying changes:** run `cabal build` inside the affected `packages/<name>/`
directory. The toolchain (GHC, cabal, ghcid, HLS, hlint, fourmolu/ormolu) is
available globally in my shell, not via a per-package dev shell — so plain
`cabal build`/`cabal repl`/`ghcid` work from the package dir. Do *not* reach for
the slow `nixosConfigurations…toplevel` build just to check that Haskell code
compiles.

**Effect system:** the code is built around the **bluefin** effect system
(`Bluefin.Eff`, `effIO`, `Bluefin.EarlyReturn`, etc.), with the experimental
`bluefin-reflex` package adding reflex/reflex-dom on top. Prefer bluefin idioms
over `mtl`/raw `IO` plumbing when extending this code. The prelude is `relude`
(modules use `NoImplicitPrelude` + `import Relude`). Other recurring tools:
`optics`, `string-interpolate` (`[i|…|]`), `shh` (shell), `aeson`.

**Formatting & linting are authoritative — don't fight them.** Haskell is
formatted with fourmolu/ormolu and must stay hlint-clean (config in
`fourmolu.yaml` and `.hlint.yaml`). The code targets `GHC2024` with a shared set
of default extensions declared per-cabal-file — rely on those rather than
scattering per-module pragmas. See [Linting](#linting) for how to run the checks.

**Haddock style**:

- Default to no Haddock; write one only where the purpose or the invariants are not evident from the name and the type.
- Haddocks should be as short as possible and should never talk about or explain the implementation.
- Instead a Haddock should describe for what purpose the function exists and which invariants inputs have to fulfill and outputs will fulfill.
- Record fields and Sumtype constructors are the most valuable place to document and get an easier bar: describe their intended meaning whenever it is worth stating.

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
