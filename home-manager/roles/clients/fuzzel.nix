{
  pkgs,
  ...
}:
{
  home.packages = [ pkgs.fuzzel ];

  # Global fuzzel configuration
  xdg.configFile."fuzzel/fuzzel.ini".source = (pkgs.formats.ini { }).generate "fuzzel.ini" {
    main = {
      font = "B612 Mono:pixelsize=20";
      prompt = "";
      width = 120;
      horizontal-pad = 5;
      vertical-pad = 5;
    };
    colors = {
      background = "eff1f5ff";
      text = "4c4f69ff";
      input = "4c4f69ff";
      prompt = "1e66f5ff";
      selection = "ccced7ff";
      selection-text = "4c4f69ff";
      selection-match = "1e66f5ff";
      match = "4c4f69ff";
      border = "1e66f5ff";
    };
    border = {
      width = 2;
      radius = 0;
    };
  };
}
