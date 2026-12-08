{
  description = "Nix Dotfiles Flake";

  inputs = {
    flake-parts.url = "github:hercules-ci/flake-parts";
    # current stable nixpkgs
    nixpkgs.url = "https://flakehub.com/f/NixOS/nixpkgs/0.2605.*";
    # unstable nixpkgs
    nixpkgs-unstable.url = "https://flakehub.com/f/NixOS/nixpkgs/0.1";
    home-manager = {
      url = "https://flakehub.com/f/nix-community/home-manager/0.2605.*";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    darwin = {
      url = "https://flakehub.com/f/nix-darwin/nix-darwin/0.2605.*";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # https://github.com/DeterminateSystems/determinate?tab=readme-ov-file#nix-darwin
    determinate.url = "https://flakehub.com/f/DeterminateSystems/determinate/3.21.0";
    git-different = {
      url = "github:WhiteAbeLincoln/git-different";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # AI coding agents (claude-code, codex, pi), repackaged and updated daily.
    # Intentionally no `inputs.nixpkgs.follows`: its `packages` output is
    # prebuilt against llm-agents' own pinned nixpkgs, so following ours would
    # rebuild from source and miss cache.numtide.com.
    llm-agents.url = "github:numtide/llm-agents.nix";
    sidra.url = "github:wimpysworld/sidra";
    # nixidy: author k8s workloads as Nix modules, render to plain YAML for
    # delivery via services.k3s.manifests (no ArgoCD, no Helm). Tracks its own
    # nixpkgs deliberately — its CRD generators pin against it.
    nixidy.url = "github:arnarg/nixidy/latest";
    # sops-nix: activation-time secret decryption (age; key derived from the
    # host's SSH ed25519 key via ssh-to-age). Replaces sealed-secrets (k8s) and
    # the git-crypt->/nix/store leak for globalhawk's runtime secrets. See
    # docs/superpowers/specs/2026-07-23-globalhawk-secrets-sops-design.md.
    sops-nix = {
      url = "github:Mic92/sops-nix";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Add the database input
    nix-index-database = {
      url = "github:nix-community/nix-index-database";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Rex, the terminal multiplexer. Prebuilt release binary plus upstream NixOS
    # and Home Manager modules; the flake.lock pins the exact release behind
    # the channel URL. Following our nixpkgs only affects the repackaging
    # (patchelf/unzip), not the binary itself.
    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/stable.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };
    # Codiff, a local diff viewer with a Rex integration. Not a flake and not in
    # nixpkgs: packages/codiff builds its terminal mode from this source, and
    # aspect/codiff reads the Rex Lua out of the same tree. Taking the source as
    # an input (rather than fetchFromGitHub) makes it available at evaluation
    # time, so that Lua can be read without import-from-derivation, and the
    # Cargo.lock in it needs no separately maintained vendor hash. Bump by
    # changing the tag and running `nix flake update codiff`.
    codiff = {
      url = "github:nkzw-tech/codiff/v1.23.1";
      flake = false;
    };
    # virby.url = "github:quinneden/virby-nix-darwin";
  };

  outputs = inputs:
    inputs.flake-parts.lib.mkFlake {inherit inputs;} {
      imports = [
        ./modules/aspect
        ./modules/flake
      ];
    };
}
