---
name: building-and-validation
description: "TRIGGER: load BEFORE ending a turn or handing back a report after creating or editing any file outside `.agents/` in this repository, BEFORE committing, BEFORE running any build, lint, format or test command, and BEFORE naming one in a plan. Never guess one, and never skip this because the change is small: commits here run no hooks. Only an agent that creates or edits files outside `.agents/` runs these commands; others only name them."
---

# Building and validating this repo

## Lint and format — authoritative

Lint and format **all languages** (Haskell, Nix, shell, …) by running the pre-commit hooks
directly on the files your change touches:

```
pre-commit run --hook-stage pre-push --files $(jj diff --name-only -r @)
```

For a stack of changes use `-r 'trunk()..@'`. All hooks are per-file, so this is as strict as `-a`
for your change; use `-a` only when asked for a full-tree check.

This is the authoritative check for any change — run it before claiming a change is done. The hooks
(configured in `flake-module.nix`) are: hlint, nixfmt, cabal2nix, nil, deadnix, statix, fourmolu,
shellcheck, cabal-gild, actionlint, ripsecrets, typos, prettier, check-merge-conflicts,
check-added-large-files, end-of-file-fixer, trim-trailing-whitespace, stylua, typstyle. They are
installed as a git `pre-push` hook only, and `jj` runs no git hooks. The user's `jj pr` / `jj push`
aliases run them over the pushed range via `jj-pre-push`, but that moves the working copy, so do
not call it yourself.

## Building a machine

Build a machine's full system (slow; use as a final check, not the inner loop):

```
nix build .\#nixosConfigurations.<hostname>.config.system.build.toplevel
```

A role directory that is not named after a host can feed several machines, so build every machine
that imports it — `home-manager/machines.nix` maps home-manager roles to hosts, and each
`nixos/machines/<host>/configuration.nix` lists that host's NixOS roles.

Haskell has a much faster inner loop — see the `haskell` skill.

## CI

CI (`.forgejo/workflows/test.yaml`) evaluates `ci.nix` and builds every machine plus
`check-pre-commit`, which is the same hook set as above.
