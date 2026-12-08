{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.programs.rex;
  inherit (pkgs.stdenv.hostPlatform) isDarwin;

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
  options.programs.rex = {
    enable = lib.mkEnableOption "Rex terminal configuration";

    settings = lib.mkOption {
      type = lib.types.attrsOf (lib.types.nullOr settingValue);
      default = {};
      example = {
        "Workspace.terminalFontName" = "Berkeley Mono Variable";
        "Workspace.tabStyle" = "vertical";
      };
      description = ''
        Rex preferences, keyed by the names Rex itself uses (as shown by
        `defaults read com.superlogical.rex` on macOS). Values set to `null`
        are left unmanaged. Unlisted keys are left to the app.
      '';
    };

    initLua = lib.mkOption {
      type = lib.types.lines;
      default = "";
      description = ''
        Contents of Rex's Lua config (`$XDG_CONFIG_HOME/rex/init.lua`), which
        holds keybindings and modes. Empty means Rex's default bindings.
      '';
    };
  };

  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      # Always own the file, even when empty, so ad-hoc edits (e.g. from Rex's
      # migration assistant) are replaced on activation.
      xdg.configFile."rex/init.lua".text =
        ''
          -- Managed by Home Manager (programs.rex).
        ''
        + cfg.initLua;

      # Rex's settings store on Linux is not known yet. Fail rather than
      # silently dropping settings; add a backend below when it is.
      assertions = [
        {
          assertion = isDarwin || lib.all (v: v == null) (lib.attrValues cfg.settings);
          message = "programs.rex.settings is only implemented on Darwin; add a backend for ${pkgs.stdenv.hostPlatform.system}.";
        }
      ];
    }

    (lib.mkIf isDarwin {
      # `defaults import` merges these keys into the domain, so preferences
      # not listed here (window frames, onboarding flags, ...) are preserved.
      targets.darwin.defaults."com.superlogical.rex" = cfg.settings;
    })
  ]);
}
