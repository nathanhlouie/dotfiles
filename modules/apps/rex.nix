{
  config,
  ...
}:
let
  inherit (config.theme.terminal)
    cursorStyle
    fontName
    fontSize
    paddingX
    ;
in
{
  flake.modules.darwin.base = {
    homebrew.casks = [ "rex-app" ];

    system.defaults.CustomUserPreferences."com.superlogical.rex" = {
      # Typography
      "Workspace.terminalFontName" = fontName;
      "Workspace.terminalFontPointSize" = fontSize;

      # Cursor
      "Workspace.terminalCursorStyle" = cursorStyle;
      "Workspace.terminalCursorStyleForced" = true;
      "Workspace.terminalCursorBlinkIntervalMilliseconds" = 0;
      "Workspace.terminalCursorBlinkUsesCustomInterval" = false;

      # Layout
      "Workspace.terminalPaddingX" = paddingX;

      # SSH
      "Workspace.sshAgentChoice" = "system";
    };
  };

  flake.modules.homeManager.base = {
    programs.zsh.initContent = ''
      if [[ -n "$REX_BIN_DIR" ]]; then
        path=("$REX_BIN_DIR" $path)
      fi
    '';
  };
}
