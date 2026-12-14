{
  pkgs,
  ...
}:
{
  programs.ghostty = {
    enable = true;
    package = pkgs.ghostty-bin;
    enableZshIntegration = true;
    settings = {
      cursor-style = "block";
      cursor-style-blink = false;
      font-family = "RobotoMono Nerd Font";
      font-size = "18";
      macos-titlebar-proxy-icon = "hidden";
      shell-integration-features = "no-cursor";
      window-padding-x = "8";
    };
  };
}
