{ build, ... }:

{
  imports = [ ../../ubiquity ];
  home.extraPackages = build.pkgs.lists.programming.python;
  programs.uv.enable = true;
}
