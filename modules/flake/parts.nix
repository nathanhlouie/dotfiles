{
  config,
  inputs,
  ...
}:
{
  imports = [
    inputs.flake-parts.flakeModules.modules
    inputs.treefmt-nix.flakeModule
  ];

  systems = [ "aarch64-darwin" ];

  perSystem =
    {
      config,
      pkgs,
      ...
    }:
    {
      treefmt = {
        projectRootFile = "flake.nix";
        programs = {
          nixfmt.enable = true;
          deadnix.enable = true;
          statix.enable = true;
        };
      };

      devShells.default = pkgs.mkShellNoCC {
        packages = [
          config.treefmt.build.wrapper
          pkgs.deadnix
          pkgs.nixd
          pkgs.nixfmt
          pkgs.statix
        ];
      };
    };

  flake.checks.aarch64-darwin.darwin =
    config.flake.darwinConfigurations.${config.identity.hostname}.system;
}
