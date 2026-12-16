{...}: {
  dotfiles = {
    sharedAspects = [
      ../../aspect/shared.nix
      {aspect.time.zone = "America/Denver";}
    ];
    hosts = {
      globalhawk = {
        class = "nixos";
        system = "x86_64-linux";
        user = "abe";
        aspects = [../../machine/globalhawk];
      };
      valkyrie = {
        class = "nixos";
        system = "x86_64-linux";
        user = "abe";
        aspects = [../../machine/valkyrie];
      };
      nighthawk = {
        class = "darwin";
        system = "aarch64-darwin";
        user = "abe";
        aspects = [../../machine/nighthawk];
      };
      HPWFYVR9VV = {
        class = "darwin";
        system = "aarch64-darwin";
        user = "abe";
        aspects = [../../machine/work-laptop];
      };
    };
  };
}
