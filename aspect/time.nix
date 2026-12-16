# The system time zone, declared once for whichever system class a host uses.
# Home Manager has no time zone of its own; it follows the system's.
{lib, ...}: let
  systemModule = {config, ...}: {
    time.timeZone = lib.mkIf (config.aspect.time.zone != null) config.aspect.time.zone;
  };
in {
  aspect = {lib, ...}: {
    options.time.zone = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "America/Denver";
      description = ''
        IANA time zone for NixOS and nix-darwin hosts. `null` leaves the
        native `time.timeZone` unmanaged.
      '';
    };
  };

  nixos = systemModule;
  darwin = systemModule;
}
