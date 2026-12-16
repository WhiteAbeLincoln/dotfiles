{lib, ...}: let
  systemModule = {
    config,
    pkgs,
    ...
  }: {
    programs.fish.enable = lib.mkDefault config.aspect.fish.enable;
    users.users.${config.aspect.host.user} = lib.mkIf config.aspect.fish.enable {
      shell = lib.mkDefault pkgs.fish;
    };
  };
in {
  imports = [../shell.nix];

  aspect = {lib, ...}: {
    options.fish.enable =
      lib.mkEnableOption ''
        fish as the primary user's shell: the system installs it and makes it
        the login shell, and Home Manager configures it
      ''
      // {default = true;};
  };

  nixos = {config, ...}: {
    imports = [systemModule];
    # NixOS gives normal users a competing mkDefault shell via
    # users.defaultUserShell, so disable that fallback for the selected user.
    users.users.${config.aspect.host.user}.useDefaultShell = lib.mkIf config.aspect.fish.enable false;
  };
  darwin = systemModule;
  homeManager = ./home.nix;
}
