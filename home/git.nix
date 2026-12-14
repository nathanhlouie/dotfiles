{
  inputs,
  ...
}:
let
  private = import inputs.nix-secrets;
in
{
  programs.git = {
    enable = true;

    ignores = [
      ".DS_Store"
    ];

    includes = private.git.includes;

    settings = {
      user.email = private.git.email;
      user.name = private.git.name;

      branch.sort = "-committerdate";
      color.ui = true;
      column.ui = "auto";
      commit = {
        verbose = true;
      };
      core = {
        editor = "vim";
      };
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
      key = private.git.signingKey;
      signByDefault = true;
    };
  };
}
