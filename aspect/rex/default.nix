{
  inputs,
  lib,
  ...
}: let
  serverIsNixosOnly = config: {
    assertion = !config.aspect.rex.server.enable;
    message = "aspect.rex.server is only implemented for NixOS hosts.";
  };
in {
  imports = [../shell.nix];

  aspect = {
    config,
    lib,
    ...
  }: {
    options.rex = {
      server = {
        enable = lib.mkEnableOption ''
          a Rex login server for the host's primary user, reachable over SSH
          and Tailscale. NixOS only
        '';

        principals = lib.mkOption {
          type = lib.types.listOf lib.types.str;
          # Tailscale login names for GitHub SSO accounts are `<username>@github`.
          default = ["tailscale:WhiteAbeLincoln@github"];
          description = ''
            Rex principals allowed to act as the primary user through the login
            server, such as `tailscale:<login>`. SSH access does not go through
            this list.
          '';
        };
      };

      client.enable =
        lib.mkEnableOption "the Home Manager Rex client"
        // {
          # The server's system-wide install provides the `rex` command,
          # terminfo and ssh fallback; the Home Manager client is for the
          # macOS app.
          default = !config.rex.server.enable;
          defaultText = lib.literalExpression "!aspect.rex.server.enable";
        };
    };
  };

  nixos = {
    imports = [
      inputs.rex.nixosModules.default
      ./nixos.nix
    ];
  };

  darwin = {config, ...}: {
    assertions = [(serverIsNixosOnly config)];
  };

  homeManager = {config, ...}: {
    imports = [
      (import ./module.nix inputs.rex)
      ./home.nix
    ];
    # Embedded Home Manager defers to its system; only a standalone
    # configuration would otherwise drop the setting silently.
    assertions = lib.optional (config.aspect.host.class == "homeManager") (serverIsNixosOnly config);
  };
}
