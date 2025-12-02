{ pkgs, ... }:
{
  systemd.user.services.hoogle = {
    Unit.Description = "Hoogle server";
    Install.WantedBy = [ "graphical-session.target" ];
    Service = {
      ExecStart = "${pkgs.ghcWithPackages}/bin/hoogle server --local --links";
      Restart = "always";
    };
  };
  home.packages = builtins.attrValues {
    inherit (pkgs)
      ghcWithPackages
      stack
      ghcid
      cabal-install
      cabal2nix
      pandoc
      hledger
      hledger-ui
      hledger-web
      ;
    haskell-language-server = pkgs.haskell.lib.compose.disableCabalFlag "hlint" pkgs.unstableHaskellPackages.haskell-language-server;
    inherit (pkgs.unstableHaskellPackages)
      ghc-debug-client
      eventlog2html
      fourmolu
      ghc-debug-brick
      hlint
      cabal-fmt
      threadscope
      nix-derivation
      ;
  };
}
