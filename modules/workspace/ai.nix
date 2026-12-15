{
  flake.modules.darwin.base = {
    my.unfreePackages = [ "antigravity-cli" ];
  };

  flake.modules.homeManager.base = {
    programs = {
      antigravity-cli.enable = true;
      pi-coding-agent.enable = true;
    };

    services.ollama.enable = true;
  };
}
