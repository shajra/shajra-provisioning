{
  build,
  config,
  pkgs,
  ...
}:

{
  imports = [ ../../ubiquity ];
  home.file = import home/file;
  # DESIGN: Work around a known Darwin Nixpkgs issue where Haskell packages
  # create `$out/lib/links/*.dylib` symlinks for the macOS linker limit,
  # causing `buildEnv` collisions in `home-manager-path`:
  #   https://github.com/NixOS/nixpkgs/issues/25627
  #   https://github.com/NixOS/nixpkgs/issues/41069
  # Specifically, `haskell.packages.${ghc}.hoogle` pulls in `cabal-install` (via
  # `hackage-revdeps`), whose `overrideScope` for Cabal 3.18 produces different
  # store paths for shared dependencies (`async`, `unordered-containers`, `tar`,
  # etc.) than the rest of `haskell.packages.${ghc}.*` (such as `fast-tags`,
  # `hlint`, `haskell-language-server`, and `stack`). Limiting linked paths to
  # `/bin` and `/share` omits the internal `/lib/links` directories without
  # rebuilding prebuilt packages.
  home.extraPackages = [
    (pkgs.buildEnv {
      name = "haskell-packages";
      paths = build.pkgs.lists.programming.haskell;
      pathsToLink = [
        "/bin"
        "/share"
      ];
      inherit (config.home) extraOutputsToInstall;
    })
  ];
  xdg.configFile = import xdg/configFile;
}
