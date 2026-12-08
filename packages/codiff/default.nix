{
  lib,
  rustPlatform,
  makeBinaryWrapper,
  git,
  # The codiff repository at a release tag (the `codiff` flake input). The
  # whole tree is needed, not just crates/: the crates `include_str!` schemas,
  # SQL, and guides from config/, core/, and bin/ at the repository root.
  src,
}: let
  # The workspace version is the release version (Cargo.toml says the terminal
  # mode is "released with the app at the version of package.json"), so a tag
  # bump moves this with it.
  version = (lib.importTOML "${src}/Cargo.toml").workspace.package.version;
in
  rustPlatform.buildRustPackage {
    pname = "codiff";
    inherit version src;

    # Every dependency is from crates.io, so the lock file alone is enough to
    # vendor them, and there is no cargoHash to keep in step with the input.
    cargoLock.lockFile = "${src}/Cargo.lock";

    # Only the terminal mode, the `codiff` binary. The Electron app is a
    # separate pnpm/Vite build that the terminal review and Rex integration
    # don't use: without it beside the binary, `codiff` defaults to `--tui`.
    cargoBuildFlags = ["-p" "codiff"];

    nativeBuildInputs = [makeBinaryWrapper];

    # The tests drive the review through a pseudo-terminal and against scratch
    # Git repositories with a configured identity, neither of which the build
    # sandbox provides. Upstream CI runs them for each release.
    doCheck = false;

    # codiff shells out to git for every review. Rex's "Review with Codiff"
    # palette runs `codiff --tui --targets` straight from the app-launched Rex
    # server, whose PATH is only the system one, so supply a git as a fallback
    # (--suffix keeps a git on the user's PATH first). `gh`, `rex`, and the
    # review agents are deliberately left to PATH: they are optional, and the
    # user's own installs carry their own authentication and configuration.
    #
    # The real binary keeps the name `codiff` (in libexec) instead of
    # wrapProgram's `.codiff-wrapped`: Rex's toggle recognises its open review
    # by the foreground process name, which must be `codiff` or `codiff-tui`.
    postInstall = ''
      mkdir -p $out/libexec/codiff
      mv $out/bin/codiff $out/libexec/codiff/codiff
      makeBinaryWrapper $out/libexec/codiff/codiff $out/bin/codiff \
        --suffix PATH : ${lib.makeBinPath [git]}
    '';

    passthru = {
      # The Lua that `codiff setup rex` writes into Rex's config directory,
      # from this exact release. Kept as a path into the source rather than
      # copied into $out, so reading it at evaluation needs no build.
      rexLua = "${src}/crates/codiff/src/rex";
    };

    meta = {
      description = "Fast local diff viewer (terminal mode)";
      homepage = "https://codiff.dev";
      changelog = "https://github.com/nkzw-tech/codiff/releases/tag/v${version}";
      license = lib.licenses.mit;
      platforms = lib.platforms.unix;
      mainProgram = "codiff";
    };
  }
