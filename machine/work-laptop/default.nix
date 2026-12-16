{...}: {
  imports = [
    ../../aspect/darwin-system.nix
    ../../aspect/ai-agents
    ../../aspect/rex
    ../../aspect/codiff
    ../../aspect/zed
    ../../aspect/raycast
  ];

  darwin = {
    imports = [
      ./darwin.nix
    ];
    system.stateVersion = 6;
  };

  homeManager = {
    imports = [./home.nix];
    home.stateVersion = "26.05";
  };
}
