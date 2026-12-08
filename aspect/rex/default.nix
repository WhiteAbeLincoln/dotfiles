{inputs, ...}: {
  nixos = {
    imports = [
      inputs.rex.nixosModules.default
      ./nixos.nix
    ];
  };

  homeManager = {
    imports = [
      (import ./module.nix inputs.rex)
      ./home.nix
    ];
  };
}
