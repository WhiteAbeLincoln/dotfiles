# Exercises the aspect namespace: input declarations and definitions merged
# from several aspects, defaults from `pkgs`, host facts and other inputs, the
# evaluated values reaching every target class, and outputs published by
# target projections into the same namespace.
{...}: {
  nixpkgs.overlays = [
    (_final: _prev: {
      aspectOptionsMarker = "from-pkgs";
    })
  ];

  aspect = {
    config,
    lib,
    pkgs,
    ...
  }: {
    options.fixture = {
      hostName = lib.mkOption {
        type = lib.types.str;
        default = config.host.hostName;
      };
      marker = lib.mkOption {
        type = lib.types.str;
        default = pkgs.aspectOptionsMarker;
      };
      value = lib.mkOption {
        type = lib.types.str;
        default = "default";
      };
      derived = lib.mkOption {
        type = lib.types.str;
        default = "${config.fixture.value}-derived";
      };
    };
  };

  # Shares the `fixture` namespace with the inputs above.
  outputs = {lib, ...}: {
    options.fixture = {
      published = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
      };
      overridden = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
      };
    };
  };

  darwin = {config, ...}: {
    environment.etc."aspect-fixture".text = config.aspect.fixture.value;
    aspect.fixture = {
      published = "from-system";
      overridden = "from-system";
    };
  };

  homeManager = {
    config,
    lib,
    ...
  }: {
    home.file.".aspect-fixture".text = config.aspect.fixture.value;
    # A system's value is only a default for its embedded Home Manager users.
    aspect.fixture.overridden = "from-home";
    # Standalone configurations have no system to inherit from.
    aspect.fixture.published = lib.mkIf (config.aspect.host.class == "homeManager") "from-home";
  };
}
