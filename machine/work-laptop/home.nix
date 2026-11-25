{
  config,
  pkgs,
  lib,
  ...
}: let
  aws = lib.getExe pkgs.unstable.awscli2;
  ensureBedrockCredentials = pkgs.writeShellScript "ensure-bedrock-credentials" ''
    # Resolve (and refresh) cached credentials without an STS request on every launch.
    if ! ${aws} configure export-credentials --profile=bedrock >/dev/null 2>&1; then
      echo "Bedrock credentials unavailable; signing in with AWS SSO..." >&2
      ${aws} sso login --profile=bedrock || exit "$?"
      ${aws} configure export-credentials --profile=bedrock >/dev/null || exit "$?"
    fi
  '';
  bedrockPackage = cmd: package:
    pkgs.symlinkJoin {
      name = "${cmd}-bedrock";
      paths = [package];
      nativeBuildInputs = [pkgs.makeWrapper];
      postBuild = ''
        wrapProgram "$out/bin/${cmd}" \
          --set AWS_PROFILE bedrock \
          --run ${lib.escapeShellArg "${ensureBedrockCredentials} || exit \"$?\""}
      '';
      meta = package.meta;
    };
in {
  programs.ai-agents.pi.settings = {
    defaultProvider = "amazon-bedrock";
    defaultModel = "us.anthropic.claude-opus-5-5";
    enabledModels = [
      "amazon-bedrock/us.anthropic.claude-fable-5-1"
      "amazon-bedrock/us.anthropic.claude-haiku-5-5"
      "amazon-bedrock/us.anthropic.claude-opus-5-5"
      "amazon-bedrock/us.anthropic.claude-sonnet-5-5"
      "amazon-bedrock/us.openai.gpt-6.1-sol"
      "amazon-bedrock/us.openai.gpt-6.1-terra"
      "amazon-bedrock/us.openai.gpt-6-astra"
      "amazon-bedrock/us.openai.gpt-6-luna"
    ];
  };

  programs.ai-agents.pi.package = lib.mkForce (bedrockPackage "pi" pkgs.llm-agents.pi);

  programs.ai-agents.omp = {
    package = lib.mkForce (bedrockPackage "omp" pkgs.llm-agents.omp);
    settings = {
      modelRoles.default = "amazon-bedrock/us.anthropic.claude-opus-5-5";
      enabledModels = config.programs.ai-agents.pi.settings.enabledModels;
    };
  };

  # TODO: move these deps to flakes/dev shells in project directories
  home.packages = [
    pkgs.unstable.rustup
    pkgs.unstable.nodejs_24
    pkgs.unstable.go
    pkgs.unstable.terraform
    pkgs.unstable.awscli2
    # Colima manages the daemon; the Docker CLI is packaged separately.
    pkgs.unstable.colima
    pkgs.unstable.docker-client
  ];
  programs.ghostty.enable = true;
  # use fastly email for all repos not covered
  # by aspect/git/home.nix includes
  programs.git.settings.user.email = "abe.white@fastly.com";
}
