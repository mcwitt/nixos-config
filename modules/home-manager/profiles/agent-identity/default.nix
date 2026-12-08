{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.profiles.agent-identity;
  profilesDir = "${config.xdg.configHome}/s6-env";
  instructions = lib.replaceStrings [ "@profilesDir@" ] [ profilesDir ] (
    builtins.readFile ./instructions.md
  );
  unsetVar = pkgs.writeText "unset-env-var" "";
  # gh tries the OS keyring after its environment. A non-credential in the
  # lower-priority slot prevents fallback if s6 unsets an empty GH_TOKEN.
  deniedToken = pkgs.writeText "github-auth-disabled" "disabled";
  guard = pkgs.writeShellApplication {
    name = "agent-gh-guard";
    runtimeInputs = [
      pkgs.jq
      pkgs.shfmt
    ];
    runtimeEnv.profilesDir = profilesDir;
    text = builtins.readFile ./guard.sh;
  };
  hooks.PreToolUse = [
    {
      matcher = "^Bash$";
      hooks = [
        {
          type = "command";
          command = lib.getExe guard;
        }
      ];
    }
  ];
  antigravityHooks.agent-github-identity.PreToolUse = [
    {
      matcher = "run_command";
      hooks = [
        {
          type = "command";
          command = lib.getExe guard;
        }
      ];
    }
  ];
in
{
  options.profiles.agent-identity = {
    enable = lib.mkEnableOption "per-command GitHub identities for agent sessions";
    tokenFile = lib.mkOption {
      type = lib.types.str;
      default = "${config.xdg.configHome}/agent-identity/github-token";
      description = "Absolute runtime path of the agent's GitHub.com token.";
    };
  };

  config = lib.mkIf cfg.enable {
    home.packages = [
      pkgs.s6
      pkgs.gh
    ];
    xdg.configFile."s6-env/github-agent".source = pkgs.linkFarm "github-agent-env" {
      GH_TOKEN = cfg.tokenFile;
      GITHUB_TOKEN = deniedToken;
      GH_ENTERPRISE_TOKEN = unsetVar;
      GITHUB_ENTERPRISE_TOKEN = deniedToken;
      GH_CONFIG_DIR = pkgs.writeText "github-agent-config-dir" "${config.xdg.configHome}/agent-identity/gh";
    };
    xdg.configFile."s6-env/github-personal".source = pkgs.linkFarm "github-personal-env" {
      GH_TOKEN = unsetVar;
      GITHUB_TOKEN = unsetVar;
      GH_ENTERPRISE_TOKEN = unsetVar;
      GITHUB_ENTERPRISE_TOKEN = unsetVar;
      GH_CONFIG_DIR = pkgs.writeText "github-personal-config-dir" "${config.xdg.configHome}/gh";
    };

    programs.antigravity-cli.context.GEMINI = instructions;
    programs.claude-code = {
      context = instructions;
      settings.hooks = hooks;
    };
    programs.codex = {
      context = instructions;
      settings.hooks = hooks;
    };
    programs.opencode.context = instructions;
    home.file.".gemini/config/hooks.json" = lib.mkIf (config.harnesses.enable or false) {
      source = (pkgs.formats.json { }).generate "antigravity-agent-identity-hooks.json" antigravityHooks;
    };

    programs.pi-coding-agent.context = instructions;
    harnesses.pi.extensions = lib.mkIf (config.harnesses.enable or false) {
      "agent-gh-guard.ts" = pkgs.replaceVars ./guard.ts { guard = lib.getExe guard; };
    };
  };
}
