{
  config,
  inputs,
  lib,
  self,
  ...
}: let
  constructors = import ../aspect/constructors.nix {
    inherit inputs lib self;
    inherit (config.dotfiles) providers;
    defaultAspectsEnabled = true;
  };
  constructorsWithoutDefaults = import ../aspect/constructors.nix {
    inherit inputs lib self;
    inherit (config.dotfiles) providers;
    defaultAspectsEnabled = false;
  };
  hosts = config.dotfiles.hosts;
  machineRootsOnly = lib.all (
    host:
      !(host ? stateVersion)
      && !(host ? modules)
      && !(host ? homeModules)
  ) (lib.attrValues hosts);
  testHome = constructors.mkConfiguration "aspect-test" {
    class = "homeManager";
    system = "x86_64-linux";
    hostName = "aspect-test";
    user = "tester";
    aspects = [
      ./tests/home-manager-aspect.nix
      {
        homeManager = {
          programs.aspect-constructor.enable = false;
        };
      }
    ];
  };
  testHomeWithoutDefaults = constructorsWithoutDefaults.mkConfiguration "aspect-test-no-defaults" {
    class = "homeManager";
    system = "x86_64-linux";
    hostName = "aspect-test";
    user = "tester";
    aspects = [
      {
        homeManager = {config, ...}: {
          home.username = "custom-user";
          home.homeDirectory = "/tmp/custom-home";
          home.stateVersion = "26.05";
          home.file.".aspect-no-defaults".text = config.aspect.host.user;
        };
      }
    ];
  };
  testDarwin = constructors.mkConfiguration "aspect-darwin-test" {
    class = "darwin";
    system = "aarch64-darwin";
    hostName = "aspect-darwin-test";
    user = "tester";
    aspects = [
      {
        darwin.system.stateVersion = 5;
        homeManager.home.stateVersion = "26.05";
      }
    ];
  };
  portableFlake = inputs.flake-parts.lib.mkFlake {inherit inputs;} {
    imports = [../aspect];

    dotfiles = {
      sharedAspects = [];
      hosts.portable-test = {
        class = "homeManager";
        system = "x86_64-linux";
        hostName = "portable-test";
        user = "tester";
        aspects = [./tests/home-manager-aspect.nix];
      };
    };

    flake.homeConfigurations.unrelated = "sentinel";
  };
  portableFlakeWithHomeNameCollision = inputs.flake-parts.lib.mkFlake {inherit inputs;} {
    imports = [../aspect];

    dotfiles = {
      sharedAspects = [];
      hosts = {
        first = {
          class = "homeManager";
          system = "x86_64-linux";
          hostName = "collision";
          user = "tester";
          aspects = [];
        };
        second = {
          class = "homeManager";
          system = "x86_64-linux";
          hostName = "collision";
          user = "tester";
          aspects = [];
        };
      };
    };
  };
  collidingHomeOutputs = builtins.tryEval (
    builtins.attrNames portableFlakeWithHomeNameCollision.homeConfigurations
  );
  # A value set once in a composition root, as a machine would.
  aspectOptionsRoot = {aspect.fixture.value = "set-once";};
  inputsOf = fixture: removeAttrs fixture ["published" "overridden"];
  expectedAspectInputs = hostName: {
    inherit hostName;
    marker = "from-pkgs";
    value = "set-once";
    derived = "set-once-derived";
  };
  testAspectHome = constructors.mkConfiguration "aspect-options-home" {
    class = "homeManager";
    system = "x86_64-linux";
    hostName = "aspect-options-home";
    user = "tester";
    aspects = [
      ./tests/aspect-options.nix
      aspectOptionsRoot
      {homeManager.home.stateVersion = "26.05";}
    ];
  };
  testAspectDarwin = constructors.mkConfiguration "aspect-options-darwin" {
    class = "darwin";
    system = "aarch64-darwin";
    hostName = "aspect-options-darwin";
    user = "tester";
    aspects = [
      ./tests/aspect-options.nix
      aspectOptionsRoot
      {
        darwin.system.stateVersion = 5;
        homeManager.home.stateVersion = "26.05";
      }
    ];
  };
  # Setting an option no selected aspect declares must fail, not be dropped.
  undeclaredAspectOption = builtins.tryEval (
    (constructors.mkConfiguration "aspect-options-undeclared" {
      class = "homeManager";
      system = "x86_64-linux";
      hostName = "aspect-options-undeclared";
      user = "tester";
      aspects = [
        {
          aspect.fixture.value = "unselected";
          homeManager.home.stateVersion = "26.05";
        }
      ];
    })
    .config
    .aspect
    .fixture
    .value
  );
  # Inputs are read-only in targets: a projection setting one must fail.
  inputSetByProjection = builtins.tryEval (
    (constructors.mkConfiguration "aspect-options-input-in-target" {
      class = "homeManager";
      system = "x86_64-linux";
      hostName = "aspect-options-input-in-target";
      user = "tester";
      aspects = [
        ./tests/aspect-options.nix
        {
          homeManager = {
            aspect.fixture.value = "from-target";
            home.stateVersion = "26.05";
          };
        }
      ];
    })
    .config
    .aspect
    .fixture
    .value
  );
in {
  perSystem = {
    pkgs,
    system,
    ...
  }:
    lib.optionalAttrs (system == "x86_64-linux") {
      checks.machine-aspect-roots = assert machineRootsOnly;
        pkgs.runCommand "machine-aspect-roots" {} "touch $out";
      checks.portable-aspect-library = assert portableFlake.homeConfigurations.unrelated == "sentinel";
      assert portableFlake.homeConfigurations."tester@portable-test".config.aspect.host.hostName == "portable-test";
        pkgs.runCommand "portable-aspect-library" {} "touch $out";
      # Catches removal of generated-name uniqueness validation, which lets mapAttrs' silently discard a host.
      checks.portable-home-output-name-collisions = assert !collidingHomeOutputs.success;
        pkgs.runCommand "portable-home-output-name-collisions" {} "touch $out";
      checks.home-manager-host-class = assert testHome.config.programs.aspect-constructor.enable == false;
      assert testHome.config.home.file.".aspect-constructor-test".text == "overridden";
      assert testHome.config.home.file.".aspect-nixpkgs-test".text == "overlay-applied";
      assert testHome.config.aspect.host
      == {
        class = "homeManager";
        system = "x86_64-linux";
        hostName = "aspect-test";
        user = "tester";
      };
      assert testHomeWithoutDefaults.config.aspect.host.user == "tester";
      assert testHomeWithoutDefaults.config.home.username == "custom-user";
      assert testHomeWithoutDefaults.config.home.file.".aspect-no-defaults".text == "tester";
        pkgs.runCommand "home-manager-host-class" {} "touch $out";
      checks.darwin-host-identity = assert testDarwin.config.networking.localHostName == "aspect-darwin-test";
      assert testDarwin.config.users.users.tester.home == "/Users/tester";
        pkgs.runCommand "darwin-host-identity" {} "touch $out";
      checks.aspect-options = let
        home = testAspectHome.config;
        darwin = testAspectDarwin.config;
        embedded = darwin.home-manager.users.tester;
      in
        assert inputsOf home.aspect.fixture == expectedAspectInputs "aspect-options-home";
        assert home.home.file.".aspect-fixture".text == "set-once";
        assert home.aspect.fixture.published == "from-home";
        assert inputsOf darwin.aspect.fixture == expectedAspectInputs "aspect-options-darwin";
        assert darwin.environment.etc."aspect-fixture".text == "set-once";
        assert darwin.aspect.fixture.overridden == "from-system";
        # Embedded Home Manager shares the system's inputs rather than its own,
        assert inputsOf embedded.aspect.fixture == inputsOf darwin.aspect.fixture;
        assert embedded.home.file.".aspect-fixture".text == "set-once";
        # inherits the system's outputs, and may override them.
        assert embedded.aspect.fixture.published == "from-system";
        assert embedded.aspect.fixture.overridden == "from-home";
        assert !undeclaredAspectOption.success;
        assert !inputSetByProjection.success;
          pkgs.runCommand "aspect-options" {} "touch $out";
    };
}
