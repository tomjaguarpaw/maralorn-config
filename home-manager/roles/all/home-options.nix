{ lib, ... }:
{
  options.myOptions = {
    hostName = lib.mkOption { type = lib.types.str; };
    colors = lib.mkOption {
      default = { };
      type = lib.types.attrs;
    };
  };
  config.myOptions.colors.accent = "3000d0";
}
