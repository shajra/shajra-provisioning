config:

{
  enable = true;
  settings = {
    General = {
      disabledTrayIcon = true;
      showStartupLaunchMessage = false;
      savePath = "${config.home.homeDirectory}/tmp/screenshots";
      savePathFixed = false;
      startupLaunch = false;

      # REVISIT: 2026-12-22: FIXABLE? Workaround below; flameshot 15 falls back to
      # native X11 when the portal is unavailable (flameshot#4827). HM#9201 still open.
      # See https://github.com/nix-community/home-manager/issues/9201
      useX11LegacyScreenshot = true;
    };
  };
}
