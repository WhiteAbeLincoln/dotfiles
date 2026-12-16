# Rex server policy for NixOS hosts, layered on the upstream NixOS module
# (rex.nixosModules.default), which stays importable but inert until a host
# opts in with `aspect.rex.server.enable` (declared in ./default.nix).
#
# The server is the login server rather than the shared one, so sessions run
# as the host's primary user (with their home, keys and tools) instead of the
# `rex` system account. Two ways in, both reaching the same per-account server
# and sessions:
# - SSH (`ssh://<user>@<host>`): Rex finds the SSH user's personal server,
#   which is the server the login server hands Tailscale callers to.
# - Tailscale Serve (`https://<host>.<tailnet>.ts.net`, port 7297), when the
#   host runs Tailscale: the host's tailscaled identifies each caller, and the
#   accounts below decide which local account they may use. 7297 rather than
#   443 keeps Serve from claiming the standard HTTPS port for all tailnet
#   traffic to the host. Needs MagicDNS and HTTPS certificates enabled for the
#   tailnet.
{
  config,
  lib,
  ...
}: let
  cfg = config.aspect.rex.server;
  user = config.aspect.host.user;
in {
  config = lib.mkIf cfg.enable {
    services.rex.loginServer = {
      enable = true;
      accounts.${user}.principals = cfg.principals;
      tailscaleServe.enable = lib.mkDefault config.services.tailscale.enable;
    };

    # The login server keeps no login session open for the account servers it
    # starts; without lingering, systemd stops them (and every session) shortly
    # after each request. SSH sessions end the same way on logout.
    users.users.${user}.linger = true;
  };
}
