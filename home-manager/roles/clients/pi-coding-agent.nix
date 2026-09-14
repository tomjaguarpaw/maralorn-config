{ pkgs, ... }:
{
  home = {
    packages = builtins.attrValues { inherit (pkgs) pi-coding-agent; };

    # Nix owns this install, so every startup network call pi makes is either useless or
    # unwanted. Also the documented way to suppress the install ping and version check.
    sessionVariables.PI_OFFLINE = "1";

    file = {
      ".pi/agent/settings.json".text = builtins.toJSON {
        theme = "light";
        quietStartup = true;
        # Pins the changelog pi would otherwise consider new, so a hands-off startup does not try
        # to write this read-only file.
        lastChangelogVersion = pkgs.pi-coding-agent.version;
      };

      ".pi/agent/models.json".text = builtins.toJSON {
        providers.zeus = {
          baseUrl = "https://llama.maralorn.de/v1";
          api = "openai-completions";
          # Required by pi even though llama-server has no auth; resolved as a literal because no
          # environment variable of this name exists.
          apiKey = "no-key";
          models = [
            {
              id = "qwen3-next-80b";
              # Must track `-c` in nixos/roles/zeus/llama-swap.nix; pi would otherwise assume its
              # 128000 default and compact too late.
              contextWindow = 98304;
            }
          ];
        };
      };
    };
  };
}
