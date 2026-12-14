{
  pkgs,
  ...
}:
{
  home.sessionVariables = {
    EDITOR = "vim";
    VISUAL = "vim";
  };

  programs.vim = {
    enable = true;

    extraConfig = ''
      set clipboard=unnamedplus
      syntax on
      filetype plugin indent on
    '';

    plugins = with pkgs.vimPlugins; [
      vim-airline
      vim-startify
    ];

    settings = {
      expandtab = true;
      ignorecase = true;
      mouse = "a";
      number = true;
      relativenumber = true;
      shiftwidth = 4;
      smartcase = true;
      tabstop = 4;
    };
  };
}
