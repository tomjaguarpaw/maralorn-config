{
  programs.opencode = {
    enable = true;
    settings = {
      # Local ollama runs on this machine (see nixos/roles/hephaistos/ollama.nix),
      # exposed via ollama's OpenAI-compatible endpoint.
      provider.ollama = {
        npm = "@ai-sdk/openai-compatible";
        name = "Ollama (local)";
        options.baseURL = "http://localhost:11434/v1";
        # Kept in sync with services.ollama.loadModels.
        models = {
          "gemma4:26b" = { };
          "qwen3:1.7b" = { };
        };
      };
    };
    tui.settings.theme = "catppuccin";
  };
}
