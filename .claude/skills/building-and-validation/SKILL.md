---
name: building-and-validation
description: "TRIGGER: load BEFORE running any build, lint, format or test command in this repository, and BEFORE stating that a change builds, passes or is done. This repo's commands are not the obvious ones: never guess one, never skip this because the change is small, and never call a change finished without it."
---

# Building and validating this repo

## Lint and format — authoritative

Lint and format **all languages** (Haskell, Nix, shell, …) by running the pre-commit hooks
directly:

```
pre-commit run --hook-stage pre-push -a
```

This is the authoritative check for any change — run it before claiming a change is done. The hooks
(configured in `flake-module.nix`) are: hlint, nixfmt, cabal2nix, nil, deadnix, statix, fourmolu,
shellcheck, cabal-gild. They normally fire on `git push`.

## Building a machine

Build a machine's full system (slow; use as a final check, not the inner loop):

```
nix build .\#nixosConfigurations.<hostname>.config.system.build.toplevel
```

Haskell has a much faster inner loop — see the `haskell` skill.

## CI

CI (`.forgejo/workflows/test.yaml`) evaluates `ci.nix` and builds every machine plus
`check-pre-commit`, which is the same hook set as above.
