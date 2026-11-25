{ pkgs, ... }:
{
  fonts = {
    enableDefaultPackages = true;
    fontconfig = {
      enable = true;
      cache32Bit = true;
      defaultFonts =
        let
          unicode-fallback = [
            "Noto Sans Symbols"
            "Noto Sans Symbols2"
          ];
        in
        {
          monospace = [ "JetBrainsMono Nerd Font" ] ++ unicode-fallback;
          sansSerif = [
            "B612"
            "Noto Sans"
          ]
          ++ unicode-fallback;
          serif = [
            "Libertinus Serif"
            "Noto Serif"
          ]
          ++ unicode-fallback;
        };
    };
    packages = builtins.attrValues {
      inherit (pkgs)
        libertinus # nice text font
        inconsolata # code font paired with libertinus
        material-icons # icons in my app
        spleen # Great if you need 8 px font, also nice on 12px.
        b612 # sans font, very good for displays
        noto-fonts # for unicode fallback
        inter
        work-sans
        ;
      inherit (pkgs.nerd-fonts) jetbrains-mono;
      google-fonts = pkgs.google-fonts.override {
        fonts = [
          "Oxanium"
          "Saira"
        ];
      };
      libertinus-serif-semibold =
        pkgs.runCommand "libertinus-serif-semibold"
          { nativeBuildInputs = [ (pkgs.python3.withPackages (ps: [ ps.fonttools ])) ]; }
          ''
            mkdir -p $out/share/fonts/opentype
            python3 - ${pkgs.libertinus}/share/fonts/opentype $out/share/fonts/opentype <<'EOF'
            import sys
            from fontTools.ttLib import TTFont

            src, out = sys.argv[1:]
            for source, style in (("Semibold", "Regular"), ("SemiboldItalic", "Italic")):
                font = TTFont(f"{src}/LibertinusSerif-{source}.otf")
                names = font["name"]
                names.removeNames(nameID=16)
                names.removeNames(nameID=17)
                names.setName("Libertinus Serif Semibold", 1, 3, 1, 0x409)
                names.setName(style, 2, 3, 1, 0x409)
                names.setName(f"LibertinusSerifSemibold-{style}", 6, 3, 1, 0x409)
                if style == "Italic":
                    font["OS/2"].fsSelection = font["OS/2"].fsSelection & ~(1 << 6) | 1
                    font["head"].macStyle |= 1 << 1
                font.save(f"{out}/LibertinusSerifSemibold-{style}.otf")
            EOF
          '';
    };
  };
}
