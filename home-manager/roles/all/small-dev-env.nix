{ pkgs, ... }:
{
  home.packages = builtins.attrValues {
    inherit (pkgs)
      nixd # nix language server
      gh
      nix-top
      nixfmt-rfc-style
      ;
  };
}
