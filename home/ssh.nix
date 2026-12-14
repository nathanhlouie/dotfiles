{
  inputs,
  ...
}:
let
  private = import inputs.nix-secrets;
in
{
  home.file.".ssh/config".text = private.sshConfig;
}
