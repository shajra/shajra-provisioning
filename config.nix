{
  build = {
    dev = false; # true, to skip Haskell.nix build for a faster dev cycle
  };

  infrastructure = {
    hackage.version = {
      apply-refact = "latest";
      fast-tags = "latest";
      ghc-events = "latest";
      ghcid = "latest";
      haskdogs = "latest";
      hasktags = "latest";
      hlint = "latest";
      hoogle = "latest";
      hp2pretty = "latest";
      stylish-haskell = "latest";
      threadscope = "latest";
    };
    haskell-nix = {
      checkMaterialization = false;
      platformSensitive = [
        "ghcid"
      ];
      # REVISIT: 2026-12-22: REPEATING: Update to latest
      # https://github.com/input-output-hk/hackage.nix/blob/master/index-state-hashes.nix
      hackage.index = {
        state = "2026-12-22T00:00:00Z";
        sha256 = "f8b6389d498de0f7e94911811ca9eefe5322b7e59b623f596234289c3fb6c391";
      };
      nixpkgs-pin = "nixpkgs-unstable";
    };
    nixpkgs = {
      config.allowUnfree = true;
      # DESIGN: inherit temporarily when a fix is still only on master
      # REVISIT: 2026-12-22: REPEATING: Drop Antigravity from this override once
      # unstable has antigravity-cli past 1.6.2; the IDE packages are kept with
      # it so the Antigravity package set comes from the same nixpkgs snapshot.
      masterPkgsOverUnstable = masterPkgs: {
        inherit (masterPkgs)
          antigravity-cli
          antigravity-ide
          antigravity-ide-fhs
          ;
      };
    };
  };

  # Options for nixos-rebuild, darwin-rebuild, home-manager provisioning
  provision = {
    # Which version of Nixpkgs passed to NixOS-style modules as 'pkgs'.
    # Specific versions are specificed in external/sources.json.
    # Options:
    #     - "stable": nixos-$RELEASE_VERSION
    #     - "unstable": nixpkgs-unstable
    pkgs = {
      system = {
        darwin = "stable";
        linux = "stable";
      };
      home = {
        darwin = "unstable";
        linux = "unstable";
      };
    };
    user = {
      shajra-93PF7L4 = rec {
        homeDirectory = "/Users/${username}";
        username = "sukant.hajra";
      };
      cake = rec {
        homeDirectory = "/home/${username}";
        username = "tnks";
      };
      lemon = rec {
        homeDirectory = "/Users/${username}";
        username = "tnks";
      };
      saas-perflab = rec {
        homeDirectory = "/home/${username}";
        username = "ec2-user";
      };
    };
  };
}
