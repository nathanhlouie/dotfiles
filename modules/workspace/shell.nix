{
  inputs,
  ...
}:
{
  flake.modules.darwin.base = {
    programs.zsh.enableGlobalCompInit = false;
  };

  flake.modules.homeManager.base =
    { pkgs, ... }:
    {
      imports = [
        inputs.nix-index-database.homeModules.nix-index
      ];

      programs = {
        zsh = {
          enable = true;
          autosuggestion.enable = true;
          fastSyntaxHighlighting.enable = true;

          history = {
            size = 50000;
            save = 50000;
            ignoreAllDups = true;
            saveNoDups = true;
            findNoDups = true;
            expireDuplicatesFirst = true;
            extended = true;
            share = true;
          };

          initContent = ''
            zstyle ':completion:*' matcher-list 'm:{a-z}={A-Z}'

            setopt PROMPT_SUBST
            _direnv_prompt() {
              if [[ -n "$IN_NIX_SHELL" ]]; then
                _direnv_badge='%F{cyan}[nix]%f '
              elif [[ -n "$DIRENV_DIR" ]]; then
                _direnv_badge='%F{green}[env]%f '
              else
                _direnv_badge=""
              fi
            }
            autoload -Uz add-zsh-hook
            add-zsh-hook precmd _direnv_prompt
            PROMPT='$_direnv_badge'"$PROMPT"
          '';
        };

        direnv = {
          enable = true;
          enableGitIntegration = true;
          config.global.hide_env_diff = true;
          nix-direnv = {
            enable = true;
            package = pkgs.lixPackageSets.stable.nix-direnv;
          };
        };

        nix-index.enable = true;
        nix-index-database.comma.enable = true;

        bat.enable = true;

        eza = {
          enable = true;
          git = true;
          icons = "auto";
        };

        fd.enable = true;

        fzf = {
          enable = true;
          defaultCommand = "fd --type f --hidden --follow --exclude .git";
          fileWidget.command = "fd --type f --hidden --follow --exclude .git";
          changeDirWidget.command = "fd --type d --hidden --follow --exclude .git";
        };

        jq.enable = true;
        ripgrep.enable = true;
        zoxide.enable = true;
      };
    };
}
