{inputs, ...}: {
  imports = [
    ../../aspect/plasma-desktop.nix
    ../../aspect/ai-agents
    ../../aspect/openlinkhub.nix
    ../../aspect/rex
  ];

  nixos = {
    imports = [
      inputs.determinate.nixosModules.default
      ./nixos.nix
    ];
    # Headless Rex server; clients connect over the existing SSH service.
    services.rex.primaryUser.enable = true;
    system.stateVersion = "26.05";
  };

  homeManager = {
    imports = [./home.nix];
    # The NixOS server already installs the Rex CLI and terminfo system-wide.
    programs.rex.enable = false;
    home.stateVersion = "26.05";
  };
}
