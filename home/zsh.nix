{
  ...
}:
{
  programs.zsh = {
    enable = true;

    autosuggestion.enable = true;

    enableCompletion = true;
    history.size = 10000;

    initContent = ''
      zstyle ':completion:*' matcher-list 'm:{a-z}={A-Z}'
    '';

    syntaxHighlighting.enable = true;
  };
}
