{self, ...}: {
  nixos = {
    config,
    lib,
    ...
  }: {
    nixpkgs.hostPlatform = config.aspect.host.system;
    networking.hostName = config.aspect.host.hostName;
    system.configurationRevision = lib.mkIf (self ? rev) self.rev;
  };

  darwin = {
    config,
    lib,
    ...
  }: {
    nixpkgs.hostPlatform = config.aspect.host.system;
    networking.hostName = config.aspect.host.hostName;
    networking.localHostName = config.aspect.host.hostName;
    system.primaryUser = config.aspect.host.user;
    system.configurationRevision = lib.mkIf (self ? rev) self.rev;
    users.users.${config.aspect.host.user}.home = lib.mkDefault "/Users/${config.aspect.host.user}";
  };

  homeManager = {
    config,
    lib,
    pkgs,
    ...
  }: {
    home.username = config.aspect.host.user;
    home.homeDirectory = lib.mkDefault (
      if pkgs.stdenv.hostPlatform.isDarwin
      then "/Users/${config.aspect.host.user}"
      else "/home/${config.aspect.host.user}"
    );
  };
}
