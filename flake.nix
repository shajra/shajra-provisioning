{

  description = "Sukant Hajra's personal machine configuration";

  inputs = {

    nix-project.url = "github:shajra/nix-project";
    devshell.follows = "nix-project/devshell";
    flake-parts.follows = "nix-project/flake-parts";
    treefmt-nix.follows = "nix-project/treefmt-nix";

    bluos-nix.url = "github:shajra/bluos-nix";
    emacs-overlay.url = "github:nix-community/emacs-overlay";
    haskell-nix.url = "github:input-output-hk/haskell.nix";
    home-manager.url = "github:shajra/home-manager/feature/lieer-address-override";
    nix-darwin.url = "github:LnL7/nix-darwin/nix-darwin-26.11";
    nur.url = "github:nix-community/NUR";
    shajra-private.url = "github:shajra/empty";
    vscode-overlay.url = "github:nix-community/nix-vscode-extensions";
    vscode-server.url = "github:nix-community/nixos-vscode-server";

    delta = {
      url = "github:dandavison/delta";
      flake = false;
    };
    adw-colors = {
      url = "github:lassekongo83/adw-colors";
      flake = false;
    };
    dircolors-solarized = {
      url = "github:seebi/dircolors-solarized";
      flake = false;
    };
    dotfiles-felixkratz = {
      url = "github:FelixKratz/dotfiles";
      flake = false;
    };
    fzf-fish = {
      url = "github:PatrickF1/fzf.fish";
      flake = false;
    };
    haskell-hls-nix = {
      url = "github:shajra/haskell-hls-nix";
      flake = false;
    };
    haskell-tags-nix = {
      url = "github:shajra/haskell-tags-nix";
      flake = false;
    };
    jankyborders = {
      url = "github:FelixKratz/JankyBorders";
      flake = false;
    };
    kaleidoscope = {
      url = "github:keyboardio/Kaleidoscope";
      flake = false;
    };
    kitty-scrollback-nvim = {
      url = "github:mikesmithgh/kitty-scrollback.nvim";
      flake = false;
    };
    lieer = {
      url = "github:gauteh/lieer";
      flake = false;
    };
    moneydance = {
      url = "tarball+https://infinitekind.com/stabledl/current/moneydance-linux.tar.gz";
      flake = false;
    };
    pointless-xcompose = {
      url = "github:leoboiko/pointless-xcompose";
      flake = false;
    };
    sf-symbols = {
      url = "https://devimages-cdn.apple.com/design/resources/download/SF-Symbols-27.dmg";
      flake = false;
    };
    sketchybar = {
      url = "github:FelixKratz/SketchyBar";
      flake = false;
    };
    sketchybar-font-dist = {
      url = "https://github.com/kvndrsslr/sketchybar-app-font/releases/download/v3.0.55/sketchybar-app-font.ttf";
      flake = false;
    };
    sketchybar-font-src = {
      url = "github:kvndrsslr/sketchybar-app-font";
      flake = false;
    };
    sketchybar-lua = {
      url = "github:FelixKratz/SbarLua";
      flake = false;
    };
    xcompose = {
      url = "github:kragen/xcompose";
      flake = false;
    };
  };

  outputs =
    inputs@{ ... }:
    inputs.flake-parts.lib.mkFlake { inherit inputs; } (
      { withSystem, ... }:
      let
        overlay = import build/overlay.nix inputs withSystem;
      in
      {
        imports = [
          inputs.nix-project.flakeModules.nixpkgs
          inputs.nix-project.flakeModules.org2gfm
          inputs.devshell.flakeModule
          inputs.treefmt-nix.flakeModule
        ];
        systems = [
          "x86_64-linux"
          "aarch64-darwin"
        ];
        perSystem =
          {
            config,
            nixpkgs,
            inputs',
            ...
          }:
          let
            build = nixpkgs.stable.extend overlay;
            build-pkgs = build.shajra-provision.infra.np.nixpkgs;
            pkgs-home = build-pkgs.home;
            pkgs-system = build-pkgs.system;
          in
          {
            _module.args.pkgs = nixpkgs.stable;
            packages.shajra-nixos-rebuild = pkgs-system.shajra-nixos-rebuild;
            packages.shajra-darwin-rebuild = pkgs-system.shajra-darwin-rebuild;
            packages.shajra-home-manager = pkgs-home.shajra-home-manager;
            packages.home-manager = inputs'.home-manager.packages.home-manager;
            apps = {
              shajra-nixos-rebuild = {
                type = "app";
                program = "${pkgs-system.shajra-nixos-rebuild}/bin/shajra-nixos-rebuild";
                inherit (pkgs-system.shajra-nixos-rebuild) meta;
              };
              shajra-darwin-rebuild = {
                type = "app";
                program = "${pkgs-system.shajra-darwin-rebuild}/bin/shajra-darwin-rebuild";
                inherit (pkgs-system.shajra-darwin-rebuild) meta;
              };
              shajra-home-manager = {
                type = "app";
                program = "${pkgs-home.shajra-home-manager}/bin/shajra-home-manager";
                inherit (pkgs-system.shajra-home-manager) meta;
              };
              home-manager = {
                type = "app";
                program = "${inputs'.home-manager.packages.home-manager}/bin/home-manager";
                inherit (inputs'.home-manager.packages.home-manager) meta;
              };
            };
            checks.ci-prebuilt-nixpkgs-split1 = build.shajra-provision.ci.prebuilt.nixpkgs.split1;
            checks.ci-prebuilt-nixpkgs-split2 = build.shajra-provision.ci.prebuilt.nixpkgs.split2;
            checks.ci-prebuilt-nixpkgs-split3 = build.shajra-provision.ci.prebuilt.nixpkgs.split3;
            checks.ci-prebuilt-nixpkgs-split4 = build.shajra-provision.ci.prebuilt.nixpkgs.split4;
            checks.ci-prebuilt-haskellnix = build.shajra-provision.ci.prebuilt.haskell-nix;
            checks.ci-prebuilt-shajra = build.shajra-provision.ci.prebuilt.shajra;
            checks.ci-build-nixpkgs-split1 = build.shajra-provision.ci.build.nixpkgs.split1;
            checks.ci-build-nixpkgs-split2 = build.shajra-provision.ci.build.nixpkgs.split2;
            checks.ci-build-nixpkgs-split3 = build.shajra-provision.ci.build.nixpkgs.split3;
            checks.ci-build-nixpkgs-split4 = build.shajra-provision.ci.build.nixpkgs.split4;
            checks.ci-build-haskellnix = build.shajra-provision.ci.build.haskell-nix;
            checks.ci-build-shajra = build.shajra-provision.ci.build.shajra;
            legacyPackages = build.shajra-provision;
            devshells.default =
              let
                inherit (nixpkgs.stable.stdenv.hostPlatform) isDarwin;
                git = "${pkgs-system.git}/bin/git";
                osCmd = if isDarwin then "shajra-darwin-rebuild" else "shajra-nixos-rebuild";
                # DESIGN: Sudo sometimes won't change HOME to the root home
                rootGitConfig = (if isDarwin then "/var" else "") + "/root/.gitconfig";
                osBootstrap =
                  if isDarwin then
                    ''sudo ${git} config set --file "${rootGitConfig}" safe.directory "$PRJ_ROOT"''
                  else
                    "true";
                osInstall = nixosCmd: if isDarwin then "sudo -H ${osCmd} switch" else "${osCmd} ${nixosCmd} --sudo";
                # Prefer a local checkout on cake; fall back to SSH from other hosts.
                privateOpts = ''--refresh --override-input shajra-private "$(if [ -d /home/tnks/src/shajra/shajra-private ]; then echo 'git+file:///home/tnks/src/shajra/shajra-private?ref=main'; else echo 'git+ssh://cake/home/tnks/src/shajra/shajra-private?ref=main'; fi)"'';
                flakeOpt = ''--flake "$PRJ_ROOT#$(hostname)" --show-trace'';
              in
              {
                commands = [
                  {
                    # REVISIT: 2026-12-22: FIXABLE? Bootstrap is incomplete
                    # For secrets, /var/root/.ssh/config should define access to cake.
                    name = "project-bootstrap";
                    help = "partial root config to run installers (missing SSH config)";
                    command = "${osBootstrap}";
                  }
                  {
                    name = "project-format";
                    help = "format all files in one command";
                    command = ''treefmt "$@"'';
                  }
                  {
                    name = "project-build";
                    help = "build both system and home configuration for this host";
                    command = "project-build-system && project-build-home";
                  }
                  {
                    name = "project-build-system";
                    help = "build both system configuration for this host";
                    command = "${osCmd} build ${flakeOpt} ${privateOpts}";
                  }
                  {
                    name = "project-build-home";
                    help = "build both home configuration for this host";
                    command = "shajra-home-manager build ${flakeOpt} ${privateOpts}";
                  }
                  {
                    name = "project-check-flake";
                    help = "run all flake checks";
                    command = "nix --print-build-logs flake check --show-trace ${privateOpts}";
                  }
                  {
                    name = "project-check-caching";
                    help = "check package caching assumptions";
                    command = "project-check-caching-prebuilt && project-check-caching-build";
                  }
                  {
                    name = "project-check-caching-prebuilt";
                    help = "check caching of expected prebuilt packages";
                    command = ''nix --print-build-logs run "$PRJ_ROOT#ci.check-prebuilt"'';
                  }
                  {
                    name = "project-check-caching-build";
                    help = "check caching of packages expected to build";
                    command = ''nix --print-build-logs run "$PRJ_ROOT#ci.check-build"'';
                  }
                  {
                    name = "project-install-system";
                    help = "install system configuration for this host (on NixOS, boot record only)";
                    command = "${osInstall "boot"} ${flakeOpt} ${privateOpts}";
                  }
                  {
                    name = "project-install-home";
                    help = "install home configuration for this host";
                    command = "shajra-home-manager switch ${flakeOpt} ${privateOpts}";
                  }
                  {
                    name = "project-activate-system";
                    help = "activate (switch) system configuration for this host";
                    command = "${osInstall "switch"} ${flakeOpt} ${privateOpts}";
                  }
                  {
                    category = "[release]";
                    name = "project-update";
                    help = "1) update project dependencies";
                    command = ''nix flake update --commit-lock-file "$@"'';
                  }
                  {
                    category = "[release]";
                    name = "project-check";
                    help = "2) check flake and builds comprehensively";
                    command = ''
                      project-check-flake \
                      && project-build \
                      && project-check-caching
                    '';
                  }
                  {
                    category = "[release]";
                    name = "project-doc-gen";
                    help = "3) generate GitHub Markdown from Org files";
                    command = ''org2gfm "$@"'';
                  }
                  {
                    category = "[release]";
                    name = "project-install";
                    help = "4) install both system and home configuration for this host";
                    command = ''
                      project-install-system && project-install-home
                    '';
                  }
                ];
                packages = [
                  config.treefmt.build.wrapper
                  config.org2gfm.finalPackage
                  pkgs-system.shajra-nixos-rebuild
                  pkgs-system.shajra-darwin-rebuild
                  pkgs-home.shajra-home-manager
                ];
              };
            treefmt.pkgs = nixpkgs.unstable;
            treefmt.programs = {
              deadnix.enable = true;
              nixfmt.enable = true;
              nixf-diagnose.enable = true;
            };
            org2gfm = {
              settings = {
                envKeep = [
                  "HOME"
                  "LANG"
                  "LOCALE_ARCHIVE"
                ];
                pathKeep = [
                  "nix"
                ];
                pathPackages = [
                  nixpkgs.stable.ansifilter
                  nixpkgs.stable.coreutils
                  nixpkgs.stable.git
                  nixpkgs.stable.gnugrep
                  nixpkgs.stable.jq
                  nixpkgs.stable.nixfmt
                  nixpkgs.stable.tree
                ];
                pathExtras = [
                  "/bin"
                ];
                exclude = [
                  "internal"
                ];
                evaluate = true;
              };
            };

          };
        flake =
          let
            configLib = import build/configurations.nix inputs withSystem;
          in
          {
            overlays.default = overlay;

            nixosConfigurations.cake = configLib.nixosConfiguration {
              system = "x86_64-linux";
              path' = machines/target/cake;
              privateModules = [
                inputs.shajra-private.nixosModules.cake
                machines/target/cake/private.nix
              ];
            };
            darwinConfigurations.shajra-93PF7L4 = configLib.darwinConfiguration {
              system = "aarch64-darwin";
              path' = machines/target/shajra-93PF7L4;
            };
            darwinConfigurations.lemon = configLib.darwinConfiguration {
              system = "aarch64-darwin";
              path' = machines/target/lemon;
            };
            homeConfigurations.shajra-93PF7L4 = configLib.homeConfiguration {
              system = "aarch64-darwin";
              path' = home/target/shajra-93PF7L4;
              privateModules = [ inputs.shajra-private.homeModules.shajra-93PF7L4 ];
            };
            homeConfigurations.cake = configLib.homeConfiguration {
              system = "x86_64-linux";
              path' = home/target/cake;
              privateModules = [ inputs.shajra-private.homeModules.cake ];
            };
            homeConfigurations.lemon = configLib.homeConfiguration {
              system = "aarch64-darwin";
              path' = home/target/lemon;
              privateModules = [ inputs.shajra-private.homeModules.lemon ];
            };
            homeConfigurations.saas-perflab = configLib.homeConfiguration {
              system = "x86_64-linux";
              path' = home/target/saas-perflab;
            };

            # DESIGN: "Slim" configurations below are for CI. These
            # avoid references to the shajra-private local Nix registry.
            # For Home Manager, these also omit packages built
            # independently, which helps avoid hitting job time and disk
            # space limits.

            nixosConfigurations.cake-slim = configLib.nixosConfiguration {
              system = "x86_64-linux";
              path' = machines/target/cake;
            };
            darwinConfigurations.shajra-93PF7L4-slim = configLib.darwinConfiguration {
              system = "aarch64-darwin";
              path' = machines/target/shajra-93PF7L4;
            };
            darwinConfigurations.lemon-slim = configLib.darwinConfiguration {
              system = "aarch64-darwin";
              path' = machines/target/lemon;
            };
            homeConfigurations.shajra-93PF7L4-slim = configLib.homeConfiguration {
              system = "aarch64-darwin";
              path' = home/target/shajra-93PF7L4/slim.nix;
            };
            homeConfigurations.cake-slim = configLib.homeConfiguration {
              system = "x86_64-linux";
              path' = home/target/cake/slim.nix;
            };
            homeConfigurations.lemon-slim = configLib.homeConfiguration {
              system = "aarch64-darwin";
              path' = home/target/lemon/slim.nix;
            };
          };
      }
    );
}
