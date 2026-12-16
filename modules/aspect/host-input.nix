# Inventory facts as the library-declared aspect input `host`, read as
# `config.host` inside aspect inputs and `config.aspect.host` in targets.
# Declared unconditionally, so the facts stay available when the bundled
# default aspects are disabled. `host` is therefore reserved: no aspect may
# declare options under it.
facts: {lib, ...}: {
  options.host = lib.mkOption {
    readOnly = true;
    type = lib.types.submodule {
      options = {
        class = lib.mkOption {type = lib.types.enum ["nixos" "darwin" "homeManager"];};
        system = lib.mkOption {type = lib.types.str;};
        hostName = lib.mkOption {type = lib.types.str;};
        user = lib.mkOption {type = lib.types.str;};
      };
    };
    default = facts;
    description = "Normalized inventory facts for the configuration being evaluated.";
  };
}
