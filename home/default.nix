{
  username,
  ...
}:
{
  imports = [
    ./antigravity.nix
    ./ghostty.nix
    ./git.nix
    ./gpg.nix
    ./ollama.nix
    ./pi.nix
    ./ssh.nix
    ./vim.nix
    ./zsh.nix
  ];

  home = {
    inherit username;
    homeDirectory = "/Users/${username}";
    stateVersion = "26.05";
  };
}
