{
  pkgs,
  config,
  ...
}: let
  user = config.aspect.host.user;
in {
  users.users.${user}.description = "Abraham White";

  environment.systemPackages = [
    pkgs.git
    pkgs.raycast
  ];
  # environment.systemPath = ["/opt/homebrew/bin"];

  # homebrew.enable = true;
  # homebrew.brews = [];
}
