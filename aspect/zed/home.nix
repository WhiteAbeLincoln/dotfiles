{
  config,
  lib,
  pkgs,
  ...
}: let
  copyReferenceTask = "Copy reference for agent";

  # Zed tasks get the editor context as ZED_* environment variables, but no
  # task can type into a particular terminal, and with several agents open
  # only the person knows which one should get it. So the reference goes to
  # the clipboard, to be pasted wherever it's wanted.
  copyReference =
    pkgs.writers.writePython3Bin "zed-copy-reference" {}
    (builtins.readFile ./copy-reference.py);
  clipboard =
    if pkgs.stdenv.hostPlatform.isDarwin
    then "/usr/bin/pbcopy"
    else lib.getExe' pkgs.wl-clipboard "wl-copy";
in {
  programs.zed-editor = {
    enable = lib.mkDefault true;
    # On macOS, Zed.app is installed by hand into /Applications and updates
    # itself; only its configuration is managed here.
    package = lib.mkDefault (
      if pkgs.stdenv.hostPlatform.isDarwin
      then null
      else pkgs.unstable.zed-editor
    );

    # Settings, keymaps and tasks are merged into Zed's own files on
    # activation rather than linked read-only, so changes made through Zed's
    # UI keep working. The values below win over the file's on each
    # activation; removing one here leaves it in the file.
    mutableUserSettings = true;
    mutableUserKeymaps = true;
    mutableUserTasks = true;

    userSettings =
      {
        vim_mode = true;
        relative_line_numbers = "enabled";
        buffer_font_family = "Berkeley Mono Variable";
        buffer_font_size = 15;
        ui_font_size = 16;
        theme = {
          mode = "system";
          light = "Gruvbox Light";
          dark = "Ayu Dark";
        };
        diff_view_style = "unified";
        lsp_document_colors = "background";
        cli_default_open_behavior = "new_window";
        project_panel.dock = "left";
        agent = {
          dock = "right";
          threads_sidebar.position = "right";
        };
        lsp.rust-analyzer.initialization_options.cargo.features = "all";
        telemetry = {
          diagnostics = false;
          metrics = false;
          anthropic_retention = false;
        };
      }
      // lib.optionalAttrs (config.aspect.shell.interactive != null) {
        # The shell's profile link rather than its store path (see
        # aspect/shell.nix), so the setting doesn't change with every update.
        terminal.shell.program = config.aspect.shell.interactive;
      };

    userTasks = [
      {
        label = copyReferenceTask;
        command = "${copyReference}/bin/zed-copy-reference";
        args = [clipboard];
        # Runs silently: the task's terminal never opens and is closed once
        # the copy is done.
        reveal = "never";
        hide = "always";
        show_summary = false;
        show_command = false;
        use_new_terminal = false;
        allow_concurrent_runs = true;
      }
    ];

    userKeymaps = [
      {
        context = "Editor";
        bindings."ctrl-alt-c" = ["task::Spawn" {task_name = copyReferenceTask;}];
      }
    ];
  };
}
