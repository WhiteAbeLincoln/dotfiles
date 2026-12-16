# The `aspect` namespace seen by target modules: one tree combining
#
# - inputs, declared and set through the aspect-level `aspect` projection and
#   evaluated once per host, mirrored here as read-only options; and
# - outputs, declared through the aspect-level `outputs` projection and set
#   by target projections, which know facts the inputs cannot (where a
#   package was installed, for example).
#
# This mirrors NixOS and Home Manager, where inputs such as
# `networking.hostName` and read-only outputs such as `home.profileDirectory`
# share one `config` tree. The inventory's host facts are the library's own
# input, `host` (see ./host-input.nix).
#
# Reading any part of the namespace evaluates which options it declares, and
# host facts feed `nixpkgs.hostPlatform` and hence `pkgs`. Option defaults
# may therefore use `pkgs`, but which options exist must not depend on it.
{
  lib,
  hostFacts,
}: let
  # Inputs are evaluated before any target exists, so their defaults can use
  # `pkgs` and `config.host` but never target configuration. `pkgs` is a
  # regular module argument and cannot be used in `imports`.
  evalNamespace = modules: pkgs:
    lib.evalModules {
      prefix = ["aspect"];
      modules = modules ++ [{_module.args.pkgs = pkgs;}];
    };

  evalInputs = host: resolved:
    evalNamespace [
      (import ./host-input.nix (hostFacts host))
      resolved.aspect
    ];

  declaredOptions = evaluation:
    lib.collect lib.isOption (removeAttrs evaluation.options ["_module"]);

  # Read-only declarations whose defaults are the evaluated input values. A
  # target definition of an input therefore fails as a second definition.
  inputDeclarations = inputs: {
    options = lib.foldl' lib.recursiveUpdate {} (map (option:
      lib.setAttrByPath (lib.tail option.loc) (lib.mkOption {
        readOnly = true;
        type = lib.types.raw;
        default = option.value;
        description = option.description or null;
      }))
    (declaredOptions inputs));
  };

  # Paths of every declared output, from the declarations alone.
  outputPaths = resolved: pkgs:
    map (option: lib.tail option.loc)
    (declaredOptions (evalNamespace [resolved.outputs] pkgs));

  # Embedded Home Manager defaults each output to its system's value, so a
  # value published by a system projection reaches Home Manager consumers.
  # The priority sits between option defaults (1500) and lib.mkDefault (1000):
  # any Home Manager definition wins. Values flow down only; a system consumer
  # of a Home Manager output asks `home-manager.users.<user>` explicitly.
  systemOutputDefaults = paths: systemAspect: {
    imports =
      map (path: {
        config = lib.setAttrByPath path (lib.mkOverride 1400 (lib.getAttrFromPath path systemAspect));
      })
      paths;
  };

  namespaceOption = resolved: inputs: pkgs: extraModules:
    lib.mkOption {
      type = lib.types.submoduleWith {
        modules =
          [
            (inputDeclarations inputs)
            resolved.outputs
            {_module.args.pkgs = pkgs;}
          ]
          ++ extraModules;
      };
      default = {};
      description = ''
        The host's aspect namespace: read-only inputs, namely the inventory's
        `host` facts and those set through the aspect-level `aspect`
        projection, and outputs declared through the aspect-level `outputs`
        projection and set by target projections.
      '';
    };
in {
  # A standalone Home Manager configuration owns its namespace.
  homeModule = host: resolved: {pkgs, ...}: {
    options.aspect = namespaceOption resolved (evalInputs host resolved pkgs) pkgs [];
  };

  # A system evaluates inputs once and hands every embedded Home Manager user
  # the same inputs, so a system and its users cannot disagree.
  # sharedModules also reaches Home Manager users beyond the primary one.
  systemModule = host: resolved: {
    config,
    pkgs,
    ...
  }: let
    inputs = evalInputs host resolved pkgs;
  in {
    options.aspect = namespaceOption resolved inputs pkgs [];
    config.home-manager.sharedModules = [
      ({pkgs, ...}: {
        options.aspect = namespaceOption resolved inputs pkgs [
          (systemOutputDefaults (outputPaths resolved pkgs) config.aspect)
        ];
      })
    ];
  };
}
