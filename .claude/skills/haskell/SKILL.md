---
name: haskell
description: "TRIGGER: load BEFORE writing or editing any Haskell source or .cabal file in this repository. Do not skip it for a small change, because the surrounding file already looks idiomatic, or because you are mid-edit."
---

# Haskell in this repo

`packages/` holds `bluefin-reflex`, `builders-configurator`, `habitica`, `nixpkgs-bot`, `rssfeeds`,
`sink-picker`, `status-script` and `vikunja-tools`. These are personal projects under active
development — treat them all as live.

## Idioms

The code is built around the **bluefin** effect system (`Bluefin.Eff`, `effIO`,
`Bluefin.EarlyReturn`, etc.), with the experimental `bluefin-reflex` package adding
reflex/reflex-dom on top. Prefer bluefin idioms over `mtl`/raw `IO` plumbing when extending this
code. The prelude is `relude` (modules use `NoImplicitPrelude` + `import Relude`). Other recurring
tools: `optics`, `string-interpolate` (`[i|…|]`), `shh` (shell), `aeson`.

The code targets `GHC2024` with a shared set of default extensions declared per-cabal-file — rely on
those rather than scattering per-module pragmas.

## Verifying changes

Run `cabal build` inside the affected `packages/<name>/` directory. The toolchain (GHC, cabal,
ghcid, HLS, hlint, fourmolu/ormolu) is available globally in my shell, not via a per-package dev
shell — so plain `cabal build`/`cabal repl`/`ghcid` work from the package dir. Do *not* reach for
the slow `nixosConfigurations…toplevel` build just to check that Haskell code compiles.

Formatting and linting are authoritative — don't fight them. Haskell is formatted with
fourmolu/ormolu and must stay hlint-clean (config in `fourmolu.yaml` and `.hlint.yaml`). Before you
finish a Haskell edit, run the check in the `building-and-validation` skill.
