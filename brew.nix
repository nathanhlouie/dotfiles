{
  config,
  ...
}:
{
  homebrew = {
    enable = true;

    taps = builtins.attrNames config.nix-homebrew.taps;

    onActivation = {
      autoUpdate = false;
      cleanup = "zap";
      extraFlags = [ "--force-cleanup" ];
      upgrade = true;
    };

    casks = [
      "bitwarden"
      "codex"
      "discord"
      "firefox"
      "google-chrome"
      "raycast"
      "rex-app"
      "spotify"
      "steam"
    ];
  };
}
