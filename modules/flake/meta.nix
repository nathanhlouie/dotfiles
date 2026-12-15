{
  config,
  inputs,
  lib,
  ...
}:
let
  private = import inputs.nix-secrets;
in
{
  options = {
    identity = {
      hostname = lib.mkOption {
        type = lib.types.str;
        description = "Primary macOS machine hostname.";
      };

      username = lib.mkOption {
        type = lib.types.str;
        description = "Primary macOS username.";
      };

      homeDirectory = lib.mkOption {
        type = lib.types.str;
        default = "/Users/${config.identity.username}";
        description = "Primary user's home directory.";
      };

      dotfilesDir = lib.mkOption {
        type = lib.types.str;
        default = "${config.identity.homeDirectory}/Documents/dotfiles";
        description = "Path to this dotfiles flake repository.";
      };

      git = lib.mkOption {
        type = lib.types.attrsOf lib.types.anything;
        description = "Private Git identity metadata imported from nix-secrets.";
      };

      sshConfig = lib.mkOption {
        type = lib.types.lines;
        description = "Private SSH host configuration imported from nix-secrets.";
      };
    };

    theme.terminal = {
      fontName = lib.mkOption {
        type = lib.types.str;
        default = "RobotoMono Nerd Font";
        description = "Primary terminal font family shared across terminal apps.";
      };

      fontSize = lib.mkOption {
        type = lib.types.int;
        default = 18;
        description = "Primary terminal font size in points.";
      };

      paddingX = lib.mkOption {
        type = lib.types.int;
        default = 8;
        description = "Horizontal terminal window padding.";
      };

      cursorStyle = lib.mkOption {
        type = lib.types.enum [
          "block"
          "bar"
          "underline"
        ];
        default = "block";
        description = "Terminal cursor shape.";
      };

      cursorBlink = lib.mkOption {
        type = lib.types.bool;
        default = false;
        description = "Whether the terminal cursor blinks.";
      };
    };
  };

  config.identity = {
    inherit (private)
      git
      hostname
      sshConfig
      username
      ;
  };
}
