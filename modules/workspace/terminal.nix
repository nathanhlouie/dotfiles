{
  config,
  ...
}:
let
  inherit (config.theme.terminal)
    cursorBlink
    cursorStyle
    fontName
    fontSize
    paddingX
    ;
in
{
  flake.modules.darwin.base =
    { pkgs, ... }:
    {
      fonts.packages = [
        pkgs.nerd-fonts.roboto-mono
      ];
    };

  flake.modules.homeManager.base =
    { pkgs, ... }:
    {
      programs.ghostty = {
        enable = true;
        package = pkgs.ghostty-bin;
        settings = {
          cursor-style = cursorStyle;
          cursor-style-blink = cursorBlink;
          font-family = fontName;
          font-size = fontSize;
          macos-titlebar-proxy-icon = "hidden";
          shell-integration-features = "no-cursor";
          window-padding-x = paddingX;
        };
      };
    };
}
