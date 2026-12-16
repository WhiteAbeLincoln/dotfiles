{
  config,
  lib,
  pkgs,
  ...
}: {
  programs.rex = {
    enable = lib.mkDefault config.aspect.rex.client.enable;

    # Own init.lua, so ad-hoc edits (e.g. from Rex's migration assistant)
    # are replaced on activation. Rex's default keybindings are used as-is,
    # plus the actions inlined from the Lua files below.
    #
    # Everything lands in the one init.lua (so `rex config check` sees all of
    # it). common.lua's helpers come first; each feature file is wrapped in
    # its own block so its private locals can't collide with another's.
    config = lib.concatStringsSep "\n" ([
        "-- Managed by Home Manager (programs.rex.config)."
        (builtins.readFile ./common.lua)
      ]
      ++ map (file: "do\n${builtins.readFile file}\nend") [
        ./zed.lua
        ./agent-send.lua
      ]);

    # Preferences set through Rex's Settings window. Only user choices are
    # listed; window frames, onboarding/prompt flags, Sparkle bookkeeping and
    # sync/session state are left to the app. Changing one of these in the UI
    # lasts until the next activation.
    settings = lib.mkIf pkgs.stdenv.hostPlatform.isDarwin {
      SUAutomaticallyUpdate = true;
      SUEnableAutomaticChecks = true;

      "Workspace.activityGrouping" = "priority";
      "Workspace.appIcon" = "spook";
      "Workspace.cursorShader" = "blazeNoTrail";
      "Workspace.cursorShadersEnabled" = true;
      "Workspace.darkThemeID" = "juniper-smoke";
      "Workspace.lightThemeID" = "newsprint-fog";
      "Workspace.interfaceStyle" = "blendTheme";
      "Workspace.paneDensity" = "comfortable";
      "Workspace.sidebarCollapsed" = false;
      "Workspace.sidebarPosition" = "left";
      "Workspace.tabBarEdge" = "top";
      "Workspace.tabIconTintMode" = "off";
      "Workspace.tabStyle" = "vertical";
      "Workspace.terminalFontName" = "Berkeley Mono Variable";
      # Published by the shell's own aspect (see aspect/shell.nix); null, and
      # so unmanaged, when no aspect installs one.
      "Workspace.terminalStartupCommand" = config.aspect.shell.interactive;

      "rex.agents.names-sessions" = false;
      "rex.server.automatic-restart-enabled" = true;
      "rex.server.block-plugin-reload-enabled" = false;
      "rex.server.run-mode" = "bundled";
      "rex.server.web-client-origin-patterns" = ["https://rex.superlogical.com"];
    };
  };
}
