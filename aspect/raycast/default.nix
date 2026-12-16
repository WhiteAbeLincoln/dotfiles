# Raycast launcher (macOS only).
#
# Neither Home Manager nor nix-darwin ships a Raycast module, so this aspect
# manages the app and the small set of preferences Raycast keeps in its plist.
# Most of Raycast's configuration (extensions, per-command hotkeys, aliases,
# snippets, quicklinks, AI settings) lives in its encrypted SQLite database
# under ~/Library/Application Support/com.raycast.macos and cannot be set
# declaratively; use Raycast's Settings → Advanced → Export/Import for those.
{lib, ...}: let
  # Values a plist can hold, so settings can be written verbatim.
  plistValue = with lib.types;
    oneOf [
      bool
      int
      float
      str
      (listOf plistValue)
      (attrsOf plistValue)
    ]
    // {description = "plist value";};

  # Spotlight search (symbolic hotkey 64), disabled, with macOS's stock
  # binding: ASCII space, virtual key code 49, Command modifier mask. XML
  # rather than the old-style `{ enabled = 0; }` syntax, which `defaults`
  # would store as strings instead of the boolean and integers macOS writes.
  disabledSpotlightHotkey = lib.concatStrings [
    "<dict>"
    "<key>enabled</key><false/>"
    "<key>value</key><dict>"
    "<key>parameters</key><array>"
    "<integer>32</integer><integer>49</integer><integer>1048576</integer>"
    "</array>"
    "<key>type</key><string>standard</string>"
    "</dict>"
    "</dict>"
  ];
in {
  aspect = {
    config,
    lib,
    pkgs,
    ...
  }: {
    options.raycast = {
      package = lib.mkPackageOption pkgs.unstable "raycast" {
        pkgsText = "pkgs.unstable";
      };

      settings = lib.mkOption {
        type = lib.types.attrsOf (lib.types.nullOr plistValue);
        default = {};
        example = {raycastGlobalHotkey = "Option-49";};
        description = ''
          Raycast preferences in the `com.raycast.macos` defaults domain, keyed
          by the names Raycast uses (see `defaults read com.raycast.macos`).
          Values set to `null` are left unmanaged, as are unlisted keys.
        '';
      };

      disableSpotlightHotkey = lib.mkOption {
        type = lib.types.bool;
        default = (config.raycast.settings.raycastGlobalHotkey or null) == "Command-49";
        defaultText = lib.literalExpression ''
          aspect.raycast.settings.raycastGlobalHotkey == "Command-49"
        '';
        description = ''
          Whether to disable Spotlight's ⌘Space shortcut so Raycast can bind
          it. Defaults to whether Raycast's global hotkey is ⌘Space.
        '';
      };
    };

    # Preferences chosen in Raycast's Settings window. Each is a default, so a
    # host can change one key without restating the rest. Window positions,
    # caches, onboarding and migration flags are left to the app.
    config.raycast.settings = lib.mapAttrs (_: lib.mkDefault) {
      # ⌘Space: modifier mask "Command", virtual key code 49 (space).
      raycastGlobalHotkey = "Command-49";
      raycastPreferredWindowMode = "default";
      raycastShouldFollowSystemAppearance = true;
      useHyperKeyIcon = false;
      showGettingStartedLink = false;
    };
  };

  darwin = {config, ...}: {
    # Installed system-wide so nix-darwin copies it to a stable
    # /Applications/Nix Apps/Raycast.app path; macOS privacy grants
    # (Accessibility, folder access) are keyed to that location.
    environment.systemPackages = [config.aspect.raycast.package];
  };

  homeManager = {
    config,
    lib,
    pkgs,
    ...
  }: let
    cfg = config.aspect.raycast;
  in {
    assertions = [
      {
        assertion = pkgs.stdenv.hostPlatform.isDarwin;
        message = "aspect/raycast configures the macOS app and cannot be used on ${pkgs.stdenv.hostPlatform.system}.";
      }
    ];

    # A standalone Home Manager host has no system projection to install the
    # app; Home Manager copies it into ~/Applications instead.
    home.packages = lib.optional (config.aspect.host.class == "homeManager") cfg.package;

    # `defaults import` merges these keys into the domain, so the runtime state
    # Raycast stores alongside them is preserved.
    targets.darwin.defaults."com.raycast.macos" = cfg.settings;

    # `-dict-add` replaces only Spotlight's entry; writing the whole
    # AppleSymbolicHotKeys dict (as targets.darwin.defaults would) would wipe
    # every other system shortcut. The stock parameters are kept so
    # re-enabling the shortcut in System Settings restores ⌘Space. macOS reads
    # this at login, so the first application may need a logout to take
    # effect.
    home.activation.raycastSpotlightHotkey = lib.mkIf cfg.disableSpotlightHotkey (
      lib.hm.dag.entryAfter ["writeBoundary"] ''
        run /usr/bin/defaults write com.apple.symbolichotkeys AppleSymbolicHotKeys \
          -dict-add 64 ${lib.escapeShellArg disabledSpotlightHotkey}
      ''
    );
  };
}
