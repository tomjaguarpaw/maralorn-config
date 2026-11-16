{ pkgs, ... }:
{
  home.packages = [
    (pkgs.python3.withPackages (
      ps:
      builtins.attrValues {
        inherit (ps)
          altair
          marimo
          matplotlib
          numpy
          numpy-financial
          pandas
          ;
      }
    ))
  ];
}
