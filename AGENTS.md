# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

This is a personal Nix dotfiles repository: a `flake-parts` flake that uses the
portable construction library in `modules/aspect` to build NixOS, nix-darwin,
and standalone Home Manager configurations from explicitly selected,
cross-environment aspects. This repository's inventory, outputs, and
maintainer checks remain local in `modules/flake`. There are currently no
standalone Home Manager inventory entries. There is no application code to
compile or test — the unit of work is a Nix evaluation that either succeeds or
fails.

## Hosts (flake outputs)

Each active host is declared in `modules/flake/inventory.nix`, which records
its host facts and selects a literal machine aspect composition root:

| Output | Platform | Machine aspect root |
|---|---|---|
| `nixosConfigurations.globalhawk` | x86_64-linux (NixOS) | `machine/globalhawk/` |
| `nixosConfigurations.valkyrie` | x86_64-linux (NixOS) | `machine/valkyrie/` |
| `darwinConfigurations.nighthawk` | aarch64-darwin (nix-darwin) | `machine/nighthawk/` |
| `darwinConfigurations.HPWFYVR9VV` | aarch64-darwin (nix-darwin) | `machine/work-laptop/` |

Output names are hostnames, which do not always match the machine directory
(e.g. the work laptop's hostname is `HPWFYVR9VV`, its root is
`machine/work-laptop/`). `inventory.nix` is the source of truth for the mapping.

### Identify the current machine first

**Before making any host-specific change, determine which machine you are
running on.** Do not assume a host from its name, the README, examples in this
file, or recent git history — agents have repeatedly edited `machine/nighthawk/`
when the operator was on the work laptop. Both are aarch64-darwin, so platform
alone does not disambiguate.

1. Run `hostname` (on macOS, also `scutil --get LocalHostName`).
2. Find the matching key under `dotfiles.hosts` in
   `modules/flake/inventory.nix` and follow its `aspects` entry to the
   `machine/<dir>/` composition root.
3. Make "this machine" changes there (or in an aspect that machine selects).
   If the hostname matches no inventory entry, stop and ask the operator.

If the request names a specific machine, edit that one, but say so if it
differs from the current machine.

## Commands

Run from the repo root so `--flake .` resolves.

```sh
# Darwin (nighthawk, work laptop) — preferred; the flake's darwin-rebuild wrapper auto-adds --flake .
nix run .#darwin-rebuild -- switch
# NixOS (globalhawk)
sudo nixos-rebuild switch --flake .#globalhawk
```

The commands above are for the operator applying a configuration. `./installer.sh
switch|build` also auto-detects the host. Agents must not build or activate a
host; the operator performs the full build and apply with `switch`.

**Agent validation is limited to syntactic validity and the current machine.**
Never evaluate another machine, even when changing shared aspects. Do not run
`nix flake check` (including `--no-build`) or evaluate host top-level `drvPath`s:
those perform broader configuration evaluation, not just syntax checks. Leave
full evaluation, builds, and application to the operator.

Check changed Nix files without evaluating configurations:

```sh
nix-instantiate --parse path/to/changed-file.nix >/dev/null
```

Formatting:

```sh
nix fmt -- --check .       # check all .nix with alejandra
nix fmt -- .               # apply formatting
```

### Testing configuration changes

This repository has no CI or habitual test runner, so do not add standalone
tests merely because they are possible. A check that nobody reliably runs is a
maintenance obligation, not dependable protection.

Use the smallest validation layer that exercises meaningful behaviour:

1. Agents check only syntactic validity of changed Nix files and formatting.
   Any machine-specific validation must be limited to the current machine;
   never evaluate other hosts. The operator owns full configuration evaluation,
   builds, and application.
2. Focused check derivations are for the operator to run when they are small
   and directly exercise observable behaviour in reusable module logic. Agents
   must not build checks or host configurations as part of validation.
3. Add Nix module assertions only for genuine safety invariants or invalid
   option combinations that the type system cannot express. Good candidates
   include missing runtime-secret declarations, unsafe network exposure, and
   internally inconsistent retention/storage settings.
4. For Kubernetes workloads, prefer native runtime contracts—startup,
   readiness, and liveness probes plus monitoring of target health—over scripts
   that inspect rendered YAML structure.
5. Put a short, one-time live acceptance checklist in an implementation plan
   when deployment behaviour must be verified. The operator runs it against
   the real host or cluster after activation; do not automatically turn it into
   a permanent Bash harness.
6. Reserve additional permanent flake checks for reusable module logic with
   observable behaviour, such as module composition or validation rules. Do not
   add a flake check that merely restates the expected shape of one host's
   rendered configuration.

Do not introduce NixOS VM tests, disposable Kubernetes clusters, YAML-shape
Bash scripts, fake `kubectl` tests, or similar infrastructure unless their
specific risk reduction clearly justifies their execution and maintenance
cost. These are especially poor fits when they model globalhawk's k3s, ZFS, or
hardware environment less faithfully than complete system evaluation plus the
human's live acceptance check.

## Architecture

The portable `modules/aspect` flake-parts module constructs configurations from
the central inventory. The repository-local inventory selects shared aspects
and one literal machine composition root per host. The library resolves those
aspects and projects them into the host's NixOS, nix-darwin, and Home Manager
module classes.

- **`modules/aspect/`** — the portable flake-parts construction library. It
  declares the inventory and aspect schemas, resolves projections, constructs
  every deployment class, supplies normalized host context, and generates
  mergeable configuration outputs. It does not depend on this repository's
  machines, packages, or policy.
- **`modules/flake/`** — repository-local configuration: the machine inventory,
  local packages and outputs, and maintainer checks for the portable library.
  Consumers importing `modules/aspect` do not inherit these checks.
- **`aspect/`** — explicitly selected repository policy and reusable behavior.
  A leaf aspect may
  contribute `nixos`, `darwin`, and/or `homeManager` projections; directory
  aspects keep their outer projection in `default.nix` and concern-specific
  implementation or option modules alongside it. Composition-only profiles
  such as `common-cli.nix` and `development.nix` combine leaves through literal
  imports. Adding a file alone never activates it.
- **`machine/<host>/default.nix`** — the host's aspect composition root. It
  literally imports selected repository aspects and projects hardware and
  genuinely host-specific deployment configuration into native target modules.
  Native NixOS, nix-darwin, and Home Manager state versions live here because
  they are machine history, not inventory facts or reusable policy.
- **`modules/nixos/`** — reusable option-bearing NixOS infrastructure,
  including the AI-agent sandbox and k3s workload/secret modules. It is reached
  through selected aspects or machine projections rather than constructor
  wiring.
- **`packages/`** — custom package definitions and per-platform package overlays. `packages/xmonad` is a git submodule (`abes-xmonad`).
- **`themes/`** — theming (gruvbox).
- **`secrets/`** — host secrets (emails, keys) imported by configs (e.g.
  `aspect/git/home.nix` and host-specific machine modules).

The former `modules/common`, `modules/common-hm`, and `modules/darwin`
directories no longer exist. Their repository policy moved into explicitly
selected aspects, while portable construction moved into `modules/aspect`.

### Key portable-aspect conventions

- **Inventory facts are normalized host context.**
  `modules/flake/inventory.nix` owns each host's class, platform, hostname, and
  user. Target modules read the read-only `config.aspect.host` record; aspect
  selections and state versions are deliberately not host facts. The library's
  bundled default aspect maps this context to native target identity options.
- **State stays native.** Each machine composition root sets its NixOS,
  nix-darwin, and Home Manager state versions directly in the corresponding
  projection. Do not move them into inventory or a reusable aspect.
- **Package policy is an aspect projection.** The explicitly selected
  `aspect/nixpkgs` policy contributes `nixpkgs.overlays` and `nixpkgs.config`.
  Constructors apply the resolved projection to NixOS, nix-darwin, and
  standalone Home Manager package sets, so `pkgs.unstable.<name>` and local
  overlays behave consistently across deployment classes.
- **Only `inputs` passes through general `specialArgs`.** Host facts are ordinary
  module options, and each target uses its module system's native `lib`. Scoped
  APIs such as a workload's `extraSpecialArgs.nixosConfig` remain separate.
- **Cross-class values live in the `config.aspect` namespace.** Like NixOS's
  `config`, it holds inputs and outputs in one tree, read as
  `config.aspect.<name>.<option>` in every target. Inputs are declared and set
  in an aspect's `aspect` projection (the machine composition root sets them
  once); they receive `lib`, `pkgs`, and the namespace (host facts are
  `config.host`), never target configuration, and are read-only in targets.
  Option defaults may use `pkgs`, but which options are declared must not.
  Outputs are declared once in an aspect's `outputs` projection and set by
  the target projection that knows the value; embedded Home Manager inherits
  the system's. Single-class values stay native options. See
  `docs/superpowers/specs/2026-12-16-aspect-options-design.md`.
- The design intent behind these patterns is documented in `docs/superpowers/specs/`. Read the relevant spec before reworking the flake entry point or the ai-agents module.

### The `programs.ai-agents` module

`aspect/ai-agents/module.nix` defines the Home Manager options used by the
AI-agent aspect to configure coding harnesses (claude-code, codex, pi) around a
shared `~/.agents/` tree. The source of truth lives in
`aspect/ai-agents/agents/`: a single `AGENTS.md` plus context docs. `@ctx/<rel>`
references in `AGENTS.md` are rewritten to the absolute deployed path under
`~/.agents/context/`, and the result is fed to each enabled agent. Skills
(`programs.ai-agents.skills`) are realised once in the store and symlinked into
both `~/.agents/skills/` (read by codex/pi) and `~/.claude/skills/` (read by
claude). It defers to upstream `programs.claude-code` / `programs.codex` where
they exist; pi is hand-rolled. The Globalhawk sandbox imports the raw
`aspect/ai-agents/home.nix` projection explicitly for its operator and special
user rather than inheriting primary-user aspects automatically.

### Scripts

When a configuration needs a script, choose the language that best fits the
task; don't default to Bash because it is already installed. Nix makes any
interpreter or compiled toolchain, and its dependencies, an ordinary build
input, so that is never a reason to choose Bash here. Bash suits short glue
that mostly runs other commands; text processing, index arithmetic,
structured data, or non-trivial control flow belong in a language such as
Python (`pkgs.writers.writePython3Bin`) or another better-suited one. Keep the
source in its own file beside the Nix that packages it.

## Secrets (git-crypt)

Some files (proprietary t2 MacBook firmware, `secrets/`) are encrypted with git-crypt. To unlock a fresh checkout:

```sh
nix run .#decrypt-secrets      # gpg --decrypt local.key.asc | git-crypt unlock -
```

**This repo is public; only `secrets/` and the t2 firmware are encrypted.** Never write a value that lives in `secrets/*.nix` (bucket names, S3 endpoints/regions, API key IDs, passwords, keys, emails) into any unencrypted committed file — including `docs/`, specs, comments, and `.nix` files outside `secrets/`. Reference the Nix attribute *path* (e.g. `secrets.restic.b2.repo`) or a generic description instead of the literal value.

## Gotchas

- On macOS/zsh, `darwin-rebuild` can fail due to `NIX_PATH` being clobbered by `/etc/zshrc`. The README documents the fix.
- This environment uses **GNU sed** (via nix). Use `sed -i`, not BSD's `sed -i ''`. Prefer the Edit tool over sed regardless.
