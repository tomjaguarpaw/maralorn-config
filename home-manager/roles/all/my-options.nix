{ lib, ... }:
{
  options.myOptions.hostName = lib.mkOption { type = lib.types.str; };
}
