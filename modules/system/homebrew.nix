{
  config,
  inputs,
  ...
}:
let
  inherit (config.identity) username;
in
{
  flake.modules.darwin.base =
    { config, ... }:
    {
      nix-homebrew = {
        enable = true;
        enableRosetta = false;
        user = username;
        mutableTaps = false;
        extraEnv = {
          HOMEBREW_NO_ANALYTICS = "1";
          HOMEBREW_NO_ENV_HINTS = "1";
        };
        taps = {
          "homebrew/homebrew-core" = inputs.homebrew-core;
          "homebrew/homebrew-cask" = inputs.homebrew-cask;
        };
      };

      homebrew = {
        enable = true;
        taps = builtins.attrNames config.nix-homebrew.taps;

        onActivation = {
          autoUpdate = false;
          cleanup = "zap";
          upgrade = true;
        };

        # App-specific casks (firefox, rex-app) are declared alongside their configs in modules/apps/.
        casks = [
          "bitwarden"
          "discord"
          "google-chrome"
          "raycast"
          "spotify"
          "steam"
        ];
      };
    };
}
