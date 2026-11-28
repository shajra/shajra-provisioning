{ build, ... }:

{
  imports = [
    ./packages
    ./theme
  ];

  home.stateVersion = "26.11";

  nix.package = build.infra.np.nixpkgs.system.nix;
}
