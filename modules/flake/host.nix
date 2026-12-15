{
  config,
  inputs,
  ...
}:
let
  inherit (config.identity) homeDirectory hostname username;
in
{
  flake.darwinConfigurations.${hostname} = inputs.darwin.lib.darwinSystem {
    modules = [
      inputs.home-manager.darwinModules.home-manager
      inputs.nix-homebrew.darwinModules.nix-homebrew
      config.flake.modules.darwin.base
      {
        home-manager = {
          useGlobalPkgs = true;
          useUserPackages = true;
          backupFileExtension = "hm-backup";
          users.${username}.imports = [ config.flake.modules.homeManager.base ];
        };
      }
    ];
  };

  flake.modules.homeManager.base = {
    home = {
      inherit homeDirectory username;
      stateVersion = "26.05";
    };

    xdg.enable = true;
  };
}
