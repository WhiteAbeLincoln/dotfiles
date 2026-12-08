{inputs, ...}: {
  darwin = {
    config,
    pkgs,
    ...
  }: {
    imports = [
      inputs.determinate.darwinModules.default
    ];
    # I'm using determinate nix, so we can't have nix-darwin manage
    # /etc/nix/nix.conf
    # https://github.com/DeterminateSystems/determinate?tab=readme-ov-file#nix-darwin
    nix.enable = pkgs.lib.mkForce false;

    determinateNix.enable = true;
    determinateNix.customSettings = {
      extra-trusted-users = "@admin ${config.dotfiles.host.user}";
    };

    # use gnu coreutils instead of macos
    # GNU sed is a separate package from coreutils. Without it /usr/bin/sed
    # (BSD) wins, contradicting the agent guidance in
    # aspect/ai-agents/agents/AGENTS.md that this environment has GNU sed.
    # The system profile precedes /usr/bin on PATH, so these shadow the BSD
    # tools.
    environment.systemPackages = [
      pkgs.coreutils
      pkgs.gnused
    ];
  };
}
