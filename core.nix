{
  pkgs,
  system,
  username,
  ...
}:
{
  nix = {
    enable = true;
    package = pkgs.lixPackageSets.stable.lix;

    settings = {
      experimental-features = [
        "nix-command"
        "flakes"
      ];
      trusted-users = [
        "root"
        username
      ];
    };

    optimise.automatic = true;
  };

  programs.nh = {
    enable = true;
    flake = "/Users/${username}/Documents/dotfiles";
    clean = {
      enable = true;
      extraArgs = "--keep 5 --keep-since 7d";
    };
  };

  nixpkgs = {
    config.allowUnfree = true;
    hostPlatform = system;
  };
}
