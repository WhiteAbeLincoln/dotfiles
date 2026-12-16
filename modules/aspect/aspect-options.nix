{lib, ...}: let
  inherit (lib) mkOption types;
in {
  options = {
    nixpkgs = {
      overlays = mkOption {
        type = types.listOf types.raw;
        default = [];
        description = "Nixpkgs overlays contributed by selected aspects.";
      };
      config = mkOption {
        type = types.lazyAttrsOf types.raw;
        default = {};
        description = "Nixpkgs configuration contributed by selected aspects.";
      };
    };
    nixos = mkOption {
      type = types.deferredModule;
      default = {};
      description = "NixOS module contributed by selected aspects.";
    };
    darwin = mkOption {
      type = types.deferredModule;
      default = {};
      description = "nix-darwin module contributed by selected aspects.";
    };
    homeManager = mkOption {
      type = types.deferredModule;
      default = {};
      description = "Home Manager module contributed by selected aspects.";
    };
    aspect = mkOption {
      type = types.deferredModule;
      default = {};
      description = ''
        Aspect input declarations and definitions, merged across selected
        aspects. Each host evaluates this module once, with `pkgs` and the
        `host` facts as module arguments, and exposes the values to its target
        modules as read-only options under `config.aspect`.
      '';
    };
    outputs = mkOption {
      type = types.deferredModule;
      default = {};
      description = ''
        Aspect output declarations, merged across selected aspects. They join
        the inputs under each target's `config.aspect`, where target
        projections set them; embedded Home Manager defaults each output to
        its system's value.
      '';
    };
  };
}
