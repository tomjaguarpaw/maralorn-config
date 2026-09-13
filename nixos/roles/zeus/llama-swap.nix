{
  config,
  lib,
  pkgs,
  ...
}:
let
  modelsDir = "/var/lib/llama-models";
  llama-server = lib.getExe' pkgs.llama-cpp-vulkan "llama-server";
in
{
  services.llama-swap = {
    enable = true;
    listenAddress = "0.0.0.0";
    port = 11435;
    settings = {
      healthCheckTimeout = 900;
      logToStdout = "both";
      sendLoadingState = true;
      models."qwen3-next-80b" = {
        ttl = 1800;
        cmd = ''
          ${llama-server}
          --port ''${PORT}
          --host 127.0.0.1
          -m ${modelsDir}/Qwen3-Next-80B-A3B-Instruct-UD-Q4_K_XL.gguf
          --gpu-layers 999
          --cpu-moe
          -fa on
          -c 98304
          --parallel 1
          -ub 2048
          --temp 0.7
          --top-p 0.8
          --top-k 20
          --min-p 0
        '';
      };
    };
  };

  services.nginx.virtualHosts."llama.maralorn.de".locations."/" = {
    proxyPass = "http://127.0.0.1:${toString config.services.llama-swap.port}";
    extraConfig = ''
      proxy_buffering off;
      proxy_read_timeout 900s;
    '';
  };

  environment.persistence.unsnapshoted.directories = [
    {
      directory = modelsDir;
      user = "maralorn";
      group = "users";
      mode = "0755";
    }
  ];
}
