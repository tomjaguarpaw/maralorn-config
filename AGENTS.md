This is my nixos config repository. It configures multiple machines. The hostnames are the filenames in nixos/machines.

A config can be tested by running:

```
nom build .\#nixosConfigurations.<hostname>.config.system.build.toplevel
```

Agents should ask for clarification/ask which of multiple options to choose
whenever multiple interpretations/options make sense.

This repo is hosted on my self-hosted forgejo code.maralorn.de not on github.

## Common Nix Patterns

### Getting executable path

Use `lib.getExe` to get the path to an executable from a package:
- Documentation: https://nixos.org/manual/nixpkgs/stable/#function-library-lib.meta.getExe
- Example: `lib.getExe pkgs.mpls` instead of `"${pkgs.mpls}/bin/mpls"`

### Inherit with attrValues pattern

Avoid `with pkgs;` by using the `inherit` syntax with `builtins.attrValues`:
```nix
home.packages = builtins.attrValues { inherit (pkgs) meld diffedit3 kdiff3; };
```
This provides better error messages and LSP support compared to `with` expressions.


