{ pkgs, lib, ... }:
{
  home.packages = [ pkgs.mcp-nixos ];

  xdg.configFile.".copilot/mcp-config.json".text = builtins.toJSON {
    mcpServers = {
      nixos = {
        command = lib.getExe pkgs.mcp-nixos;
        args = [ ];
        tools = [ ];
      };
    };
  };
}
