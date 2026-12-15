{
  config,
  ...
}:
let
  inherit (config.identity) git sshConfig;
in
{
  flake.modules.homeManager.base =
    { pkgs, ... }:
    {
      programs = {
        git = {
          enable = true;

          ignores = [
            ".DS_Store"
          ];

          inherit (git) includes;

          settings = {
            user = {
              inherit (git) email name;
            };

            branch.sort = "-committerdate";
            color.ui = true;
            column.ui = "auto";
            commit.verbose = true;
            core.editor = "vim";
            diff = {
              algorithm = "histogram";
              colorMoved = "plain";
              mnemonicPrefix = true;
              renames = true;
            };
            fetch = {
              all = true;
              prune = true;
              pruneTags = true;
            };
            help.autocorrect = "prompt";
            init.defaultBranch = "main";
            merge.conflictstyle = "zdiff3";
            pull.rebase = true;
            push = {
              autoSetupRemote = true;
              default = "simple";
              followTags = true;
            };
            rebase = {
              autoSquash = true;
              autoStash = true;
              updateRefs = true;
            };
            rerere = {
              autoupdate = true;
              enabled = true;
            };
            tag.sort = "version:refname";
          };

          signing = {
            format = "openpgp";
            key = git.signingKey;
            signByDefault = true;
          };
        };

        delta = {
          enable = true;
          enableGitIntegration = true;
          options = {
            line-numbers = true;
            navigate = true;
          };
        };

        vim = {
          enable = true;
          defaultEditor = true;

          extraConfig = ''
            set clipboard=unnamedplus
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

        ssh = {
          enable = true;
          enableDefaultConfig = false;
          includes = [
            "${pkgs.writeText "ssh-private-config" sshConfig}"
          ];
          settings."*" = {
            AddKeysToAgent = "yes";
            IgnoreUnknown = "UseKeychain";
            UseKeychain = "yes";
            ServerAliveInterval = 60;
            ServerAliveCountMax = 3;
            ControlMaster = "auto";
            ControlPath = "~/.ssh/master-%r@%n:%p";
            ControlPersist = "10m";
          };
        };

        gpg.enable = true;
      };

      services.gpg-agent = {
        enable = true;
        pinentry.package = pkgs.pinentry_mac;
      };
    };
}
