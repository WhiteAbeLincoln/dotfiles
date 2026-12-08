# Local extensions to the upstream Rex Home Manager module
# (rex.homeManagerModules.default), which owns programs.rex.{enable,package,
# terminfo,sshGuard,config} and services.rex. This adds what upstream lacks:
# the macOS app's preferences, and a package that defers to the app's CLI.
rexFlake: {
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.programs.rex;
  inherit (pkgs.stdenv.hostPlatform) isDarwin system;

  flakeRex = rexFlake.packages.${system}.rex;

  # The macOS app bundles its own `rex` CLI next to the server it runs, and
  # Sparkle keeps both updated together. Put that CLI on PATH instead of the
  # flake's pinned build, so the CLI never lags the app's server. The terminfo
  # entry and ssh guard still come from the flake package's share/, so
  # upstream's terminfo and sshGuard options keep working (they read
  # `${package}/share/...`, and are forced off when package is null).
  appRex =
    pkgs.runCommand "rex-app-cli" {
      meta = {
        description = "Rex CLI bundled with /Applications/Rex.app";
        mainProgram = "rex";
        platforms = lib.platforms.darwin;
      };
    } ''
      mkdir -p $out/bin
      ln -s ${lib.escapeShellArg "${cfg.appPath}/Contents/Helpers/Rex Server.rex/Contents/MacOS/rex"} $out/bin/rex
      ln -s rex $out/bin/rex-open
      ln -s ${flakeRex}/share $out/share
    '';

  # Values Rex's settings store can hold. Kept to plist-representable types so
  # the Darwin backend can write them verbatim; a future Linux backend must
  # accept the same set.
  settingValue = with lib.types;
    oneOf [
      bool
      int
      float
      str
      (listOf settingValue)
      (attrsOf settingValue)
    ]
    // {description = "Rex setting value";};
in {
  imports = [rexFlake.homeManagerModules.default];

  options.programs.rex = {
    appPath = lib.mkOption {
      type = lib.types.str;
      default = "/Applications/Rex.app";
      description = ''
        Location of the Rex macOS app. On Darwin, `programs.rex.package`
        defaults to a shim exposing the CLI bundled inside it.
      '';
    };

    settings = lib.mkOption {
      type = lib.types.attrsOf (lib.types.nullOr settingValue);
      default = {};
      example = {
        "Workspace.terminalFontName" = "Berkeley Mono Variable";
        "Workspace.tabStyle" = "vertical";
      };
      description = ''
        Rex app preferences, keyed by the names Rex itself uses (as shown by
        `defaults read com.superlogical.rex` on macOS). Values set to `null`
        are left unmanaged. Unlisted keys are left to the app.
      '';
    };
  };

  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      # The settings are the macOS app's preferences; a Linux Rex has no app
      # and no known settings store. Fail rather than silently dropping them.
      assertions = [
        {
          assertion = isDarwin || lib.all (v: v == null) (lib.attrValues cfg.settings);
          message = "programs.rex.settings configures the macOS app and has no backend on ${system}.";
        }
      ];
    }

    (lib.mkIf isDarwin {
      programs.rex.package = lib.mkDefault appRex;

      # `defaults import` merges these keys into the domain, so preferences
      # not listed here (window frames, onboarding flags, ...) are preserved.
      targets.darwin.defaults."com.superlogical.rex" = cfg.settings;
    })
  ]);
}
