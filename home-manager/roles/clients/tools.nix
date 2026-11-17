{ pkgs, ... }:
{
  home.packages = builtins.attrValues {
    inherit (pkgs)
      copilot-language-server
      github-copilot-cli
      glow # for nixpkgs-review
      graphviz
      inbox
      nix-diff
      nixpkgs-review
      parallel
      texliveMedium
      tinymist
      typst
      typstyle
      wichteln
      poppler-utils
      pdftk
      qpdf
      ;
    interleave-scans = pkgs.writeShellApplication {
      name = "interleave-scans";
      runtimeInputs = [ pkgs.qpdf ];
      text = ''
        if [[ $# -lt 3 || $# -gt 4 || ( $# -eq 4 && $4 != --no-reverse ) ]]; then
          echo "Usage: interleave-scans FRONT.pdf BACK.pdf OUT.pdf [--no-reverse]" >&2
          exit 1
        fi
        range="z-1"
        if [[ $# -eq 4 ]]; then
          range="1-z"
        fi
        qpdf --collate --empty --pages "$1" 1-z "$2" "$range" -- "$3"
      '';
    };
  };
}
