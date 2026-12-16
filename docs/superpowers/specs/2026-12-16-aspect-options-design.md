# Aspect options

**Status:** approved
**Date:** 2026-12-16

## Relationship to the existing design

This design extends `2026-08-20-portable-aspect-library-design.md` with two
aspect projections, `aspect` and `outputs`, which together form a host-wide
`config.aspect` namespace in every target. It refines the "native overrides"
principle of `2026-08-19-aspect-oriented-flake-parts-design.md`: concerns that
span more than one deployment class are parameterised through aspect options;
single-class aspects keep using native overrides.

It supersedes the 2026-08-20 design's target host context: inventory facts
are no longer a separate `config.dotfiles.host` record but the library's own
input in the namespace, `config.aspect.host`.

## Problem

A concern selected once often projects into several classes. Fish enables
itself in NixOS or nix-darwin and in Home Manager; Rex runs a server on NixOS
hosts and a client in Home Manager elsewhere. Each projection currently carries
its own copy of the decision, so changing it means overriding every native
option separately, and nothing keeps the copies consistent. The inventory's
`time.timeZone` TODO is the same problem.

Values that span classes need a single home that:

- is declared next to the aspect that consumes it and set in one place, the
  machine composition root;
- is typed, and fails when set for an aspect that is not selected;
- can default from the host's package set and inventory facts;
- is readable from every target class.

Some shared facts are instead known only inside a target, such as where a
package was installed. Consumers in other aspects need those too, through the
same namespace, without each class re-declaring them.

## Design

`config.aspect` follows NixOS and Home Manager, where inputs such as
`networking.hostName` and read-only outputs such as `home.profileDirectory`
share one `config` tree. It holds:

- **inputs**, declared and set through the aspect-level `aspect` projection,
  evaluated once per host, and read-only in targets; and
- **outputs**, declared once through the aspect-level `outputs` projection and
  set by target projections.

Consumers read both as `config.aspect.<name>.<option>`.

### The `aspect` projection

The aspect schema gains `aspect`, a deferred module merged across selected
aspects like `nixos`, `darwin`, and `homeManager`. Aspects use it both to
declare options and to set them, under a namespace named after the aspect:

```nix
# aspect/fish/default.nix
{...}: {
  aspect = {lib, ...}: {
    options.fish.enable = lib.mkEnableOption "fish" // {default = true;};
  };
  darwin = {config, lib, ...}: {
    programs.fish.enable = lib.mkDefault config.aspect.fish.enable;
  };
  homeManager = {config, lib, ...}: {
    programs.fish.enable = lib.mkDefault config.aspect.fish.enable;
  };
}

# machine/<host>/default.nix
{
  imports = [../../aspect/fish];
  aspect.fish.enable = false;
}
```

### Inputs

Inputs are evaluated before any target configuration exists. Their module
system receives exactly:

| Argument | Source |
| --- | --- |
| `lib` | The library's Nixpkgs `lib`. |
| `pkgs` | The package set of the target evaluating the options. |
| `config` | The aspect option namespace itself, including `config.host`. |

Defaults never read target configuration. A default that needs another
concern's state reads that concern's aspect option instead (for example
`config.fish.enable`), moving the shared fact into aspect options where
necessary. This keeps the data flow one-directional: inventory and aspect
options in, target configuration out.

`pkgs` is a regular module argument and cannot be used in `imports`.

### Host facts

The library declares one input itself: `host`, the normalized inventory facts
(`class`, `system`, `hostName`, `user`). Aspect inputs read them as
`config.host`, and targets as `config.aspect.host`, like any other input. It
is declared unconditionally, so it remains available when the bundled default
aspects are disabled, and `host` is reserved: an aspect declaring options
under it fails with a duplicate declaration.

Host facts are no longer available to aspect-level `imports`. Nothing used
that; per-class behavior is chosen by projections.

### Evaluation

Each host evaluates the `aspect` module exactly once, with
`lib.evalModules` and prefix `aspect`, inside one target:

- NixOS and nix-darwin hosts evaluate it in the system, using the system's
  `pkgs`. The same evaluated inputs back the system's `config.aspect` and,
  through `home-manager.sharedModules`, every embedded Home Manager user's.
  Embedded Home Manager uses the system package set (`useGlobalPkgs`), so
  defaults are the ones Home Manager would have computed itself.
- Standalone Home Manager hosts evaluate it in Home Manager, with Home
  Manager's `pkgs`.

Each target declares `config.aspect` as a submodule whose input options are
read-only mirrors of that evaluation, defaulting to the evaluated values. A
target definition of an input is therefore a second definition of a read-only
option and fails. Input values are set only through the aspect-level `aspect`
projection.

### Outputs

Some facts are target outputs that other aspects consume, such as the stable
path of the user's shell: it depends on which package was installed and into
which profile, which only the installing projection knows. Such a value
cannot be an input, since inputs cannot depend on target configuration, and
consumers must not reconstruct it, or they break when the installing aspect
changes how it installs.

An aspect declares such a value once in its `outputs` projection, a deferred
module of option declarations sharing the namespace with inputs:

```nix
# aspect/shell.nix
{...}: {
  outputs = {lib, ...}: {
    options.shell.interactive = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
    };
  };
}

# aspect/fish/home.nix: fish is installed by Home Manager, so it publishes.
aspect.shell.interactive = lib.mkIf config.programs.fish.enable
  "${config.home.profileDirectory}/bin/${config.programs.fish.package.meta.mainProgram}";

# aspect/rex/home.nix
"Workspace.terminalStartupCommand" = config.aspect.shell.interactive;
```

Every target includes the output declarations in its `config.aspect`
submodule; output declarations receive the same `lib` and `pkgs` arguments as
inputs, and `config` is the whole namespace, including `config.host`. The aspect that
installs the thing publishes the value from its own projection; consumers
import the declaring aspect by literal path and read it.

In embedded Home Manager, each output defaults to the system's value at a
priority between option defaults and `lib.mkDefault`, so a Home Manager
definition always wins. If fish moved from Home Manager to the system, only
the fish aspect would change: its system projection would publish the system
profile path, and Home Manager consumers would inherit it. Values flow from
the system down only; a system consumer of a Home Manager output reads
`home-manager.users.<user>` explicitly, since automatic flow in both
directions invites cycles.

An input and an output cannot share an option path; the module system
reports the duplicate declaration.

### Cycles

`pkgs` is computed from target `nixpkgs.*` options. A projection that sets a
`nixpkgs.*` option from an aspect option, while some aspect option defaults
from `pkgs`, forms a cycle. Package policy therefore stays in the aspect-level
`nixpkgs` projection, which cannot see aspect option values.

Host facts add a second constraint. `nixpkgs.hostPlatform` is set from
`config.aspect.host.system`, and reading any part of the namespace evaluates
which options it declares. Option defaults may therefore use `pkgs`, but
which options are declared must not depend on it: a declaration such as
`options = lib.optionalAttrs pkgs.stdenv.isDarwin {...}` is infinite
recursion. NixOS imposes the same rule on `config`-dependent declarations.

Aspect-level code cannot branch on aspect option values (for example to choose
`imports`): the values exist only once a target evaluates them.

### Optional dependencies between aspects

An aspect that reacts to another aspect without requiring it reads the option
with a fallback, e.g. `config.aspect.fish.enable or false`. An aspect that
requires another imports it by literal path; the module system deduplicates
the import.

This is a stopgap. Whether an aspect is present is not part of the option
schema, so every optional reader carries its own fallback, and a misspelt
namespace silently reads as absent.

#### Deferred: load every aspect, activate with `enable`

The intended fix matches NixOS and Home Manager: every aspect is loaded for
every host and declares `aspect.<name>.enable`, defaulting to `false`.
Composition roots and profiles set `enable` instead of importing paths
(profiles with `lib.mkDefault`, so a host can opt out), projections are
guarded by `lib.mkIf config.aspect.<name>.enable`, and external modules are
imported unconditionally but stay inert. Reading another aspect's options then
needs no fallback, and requiring another aspect means enabling it.

This is deferred until the repository uses aspects consistently. Adopting it
requires:

- Revisiting explicit activation ("adding a file has no effect") and the
  non-goal of activating files from directory contents. A single literal list
  of all aspects would keep `misc/find_dead_nix.py` reachability without
  filesystem discovery; the principle becomes "adding a file has no effect
  until it is enabled".
- Keeping activation free of `pkgs`: `enable` defaults may depend only on
  `host` facts and other `enable` values, or activation itself joins the
  `pkgs` cycle described above.
- Accepting that disabled aspects' declarations and guarded projections are
  still evaluated for every host, as NixOS evaluates all of its modules.

## When to add an aspect option

Add one when a value is consumed by more than one class, or coordinates more
than one projection of the same concern. Make it an input when it can be
decided from inventory, `pkgs`, and other inputs, and an output when only a
target knows it. A value used by a single class stays
a native option, declared by an option module the aspect imports into that
class (as `programs.rex.settings` is). Selection remains the activation
mechanism; an `enable` option is for concerns that need to be switched off
coherently after selection.

## First consumers

- **Fish:** `aspect.fish.enable` drives the system `programs.fish.enable`, the
  primary user's login shell, and Home Manager's `programs.fish.enable`.
- **Rex:** `aspect.rex.server` replaces the NixOS-only
  `services.rex.primaryUser` options, and `aspect.rex.client.enable` defaults
  to the opposite of `server.enable`, replacing Globalhawk's separate Home
  Manager override. The client's terminal startup command reads the
  `aspect.shell.interactive` output published by the fish aspect.

## Validation

A maintainer check (`checks.aspect-options`) builds synthetic standalone Home
Manager and nix-darwin hosts and verifies merged declarations, defaults from
`pkgs`, host facts and other aspect options, a value set once reaching every
class, the embedded Home Manager configuration sharing the system's inputs,
outputs published by projections and inherited (and overridable) in embedded
Home Manager, and failure both when setting an undeclared aspect option and
when a projection sets an input.
