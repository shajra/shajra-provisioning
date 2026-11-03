{ build, ... }:

{
  imports = [ ../../ubiquity ];
  home.extraPackages = build.pkgs.lists.programming.cloud;
  programs.awscli.enable = true;
  services.podman.enable = true;
}
