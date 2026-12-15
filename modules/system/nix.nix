{
  config,
  inputs,
  ...
}:
let
  inherit (config.identity) dotfilesDir username;
in
{
  flake.modules.darwin.base =
    {
      config,
      lib,
      pkgs,
      ...
    }:
    {
      options.my.unfreePackages = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        description = "Explicit allowlist of unfree nixpkgs package names.";
      };

      config = {
        nix = {
          enable = true;
          package = pkgs.lixPackageSets.stable.lix;
          channel.enable = false;

          registry.nixpkgs.flake = inputs.nixpkgs;
          nixPath = [ "nixpkgs=${inputs.nixpkgs}" ];

          settings = {
            experimental-features = [
              "nix-command"
              "flakes"
            ];
            fallback = true;
            keep-derivations = true;
            keep-outputs = true;
            trusted-users = [
              "root"
              username
            ];
            use-xdg-base-directories = true;
          };

          optimise.automatic = true;
        };

        programs.nh = {
          enable = true;
          flake = dotfilesDir;
          clean = {
            enable = true;
            extraArgs = "--keep 5 --keep-since 7d";
          };
        };

        nixpkgs = {
          config.allowUnfreePredicate = pkg: builtins.elem (lib.getName pkg) config.my.unfreePackages;
          hostPlatform = "aarch64-darwin";
        };
      };
    };
}
