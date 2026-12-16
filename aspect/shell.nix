# The user's interactive shell, as published by the aspect that installs it.
#
# Only the installing projection knows which package it installed and into
# which profile, so it sets the path; consumers (terminal emulators, editors)
# read it rather than reconstructing it, and keep working if the shell moves
# between Home Manager and the system. Aspects that publish or read the path
# import this file by literal path.
{...}: {
  outputs = {lib, ...}: {
    options.shell.interactive = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = "/etc/profiles/per-user/alice/bin/fish";
      description = ''
        Stable path of the primary user's interactive shell: a profile link
        rather than a store path, so it survives shell updates. `null` when
        no selected aspect installs one.
      '';
    };
  };
}
