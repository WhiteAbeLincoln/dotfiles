{
  config,
  lib,
  pkgs,
  ...
}: let
  codiff = pkgs.codiff;
  codiffSettings.text = builtins.toJSON {
    settings.agentBackend = "pi";
  };
in {
  home.packages = [codiff];

  # Walkthroughs use pi. Unconfigured, codiff takes the first agent CLI it finds
  # in a fixed order (codex, claude, opencode, pi, agy), and several of those
  # are installed. The model is left to pi's own default (`piModel` unset).
  #
  # codiff reads this from $XDG_CONFIG_HOME/codiff when that is set, and
  # otherwise ~/.codiff; Home Manager sets XDG_CONFIG_HOME exactly when
  # xdg.enable is on. A read-only store link is safe here: the terminal build
  # only reads the file. The desktop app and the gateway's first-run
  # "[A]pp or [t]ui?" question would write it, but that question is only
  # asked when the app is installed beside the binary, which this package
  # never is.
  xdg.configFile."codiff/codiff.jsonc" = lib.mkIf config.xdg.enable codiffSettings;
  home.file.".codiff/codiff.jsonc" = lib.mkIf (!config.xdg.enable) codiffSettings;

  # What `codiff setup rex` would write, made declarative, since init.lua is
  # owned by Home Manager (programs.rex.config) and setup would edit it.
  #
  # Setup writes three things beside init.lua: `require("codiff")` at its top;
  # codiff.lua, the user's settings, which calls `require("codiff_open")`; and
  # codiff_open.lua, a `local BIN = "<launcher>"` line followed verbatim by the
  # release's crates/codiff/src/rex/codiff_open.lua, which ends by returning a
  # function of the settings. Here the upstream action file is wrapped in a Lua
  # function instead of being a module, so everything stays in the one
  # init.lua (and `rex config check` sees all of it), BIN is the store path of
  # this exact build, and the action tracks the pinned release. ./rex.lua plays
  # the part of codiff.lua.
  #
  # actions.lua (the "codiff: agents" and "codiff: send" actions) is not part
  # of this: the binary embeds it and runs it with `rex do <tempfile>`.
  programs.rex.config = lib.mkIf config.programs.rex.enable (lib.mkAfter (lib.concatStringsSep "\n" [
    "-- Codiff: the action `codiff setup rex` installs, from ${codiff.name}."
    "local function codiff_open()"
    # A JSON string is a valid Lua string literal for a store path.
    "local BIN = ${builtins.toJSON (lib.getExe codiff)}"
    (builtins.readFile "${codiff.rexLua}/codiff_open.lua")
    "end"
    (builtins.readFile ./rex.lua)
  ]));
}
