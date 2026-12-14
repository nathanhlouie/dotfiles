{
  inputs,
  system,
  ...
}:
{
  home.packages = [
    inputs.pi.packages.${system}.pi
  ];
}
