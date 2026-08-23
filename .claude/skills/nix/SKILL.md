---
name: nix
description: "TRIGGER: load BEFORE writing or editing any Nix code in this repository. Do not skip it for a one-line change, because you are copying an existing pattern, or because you are mid-edit."
---

# Nix patterns in this repo

Use `lib.getExe` to get an executable's path out of a package — `lib.getExe pkgs.mpls`, never
`"${pkgs.mpls}/bin/mpls"`.
Reference: <https://nixos.org/manual/nixpkgs/stable/#function-library-lib.meta.getExe>

Avoid `with pkgs;` by using `inherit` inside `builtins.attrValues`:

```nix
home.packages = builtins.attrValues { inherit (pkgs) meld diffedit3 kdiff3; };
```

This gives better error messages and LSP support than a `with` expression.

## Verifying changes

Formatting and linting are authoritative — don't fight them (nixfmt, deadnix, statix, nil). Before
you finish a Nix edit, run the check in the `building-and-validation` skill.
