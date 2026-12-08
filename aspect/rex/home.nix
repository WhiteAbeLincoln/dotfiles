{
  config,
  lib,
  ...
}: {
  imports = [./module.nix];

  programs.rex = {
    enable = lib.mkDefault true;

    # init.lua stays empty: Rex's default keybindings are used as-is.

    # Preferences set through Rex's Settings window. Only user choices are
    # listed; window frames, onboarding/prompt flags, Sparkle bookkeeping and
    # sync/session state are left to the app. Changing one of these in the UI
    # lasts until the next activation.
    settings = {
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
      # The per-user profile path stays stable across generations, unlike the
      # fish store path.
      "Workspace.terminalStartupCommand" = "/etc/profiles/per-user/${config.home.username}/bin/fish";

      "rex.agents.names-sessions" = false;
      "rex.server.automatic-restart-enabled" = true;
      "rex.server.block-plugin-reload-enabled" = false;
      "rex.server.run-mode" = "bundled";
      "rex.server.web-client-origin-patterns" = ["https://rex.superlogical.com"];
    };
  };
}
