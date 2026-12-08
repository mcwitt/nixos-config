{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.harnesses;
  statuslineScript = import ./statusline.nix { inherit config pkgs; };
  tmuxStateHooks = import ./tmux-state.nix { inherit config pkgs; };
in
{
  config = lib.mkIf cfg.enable {

    home.packages = [
      pkgs.sox # for voice mode
    ];

    programs.claude-code = {
      enable = true;
      enableMcpIntegration = true;

      # Claude Code writes its own preferences to settings.json. Activation
      # merges the declared keys into the writable file; other keys persist.
      mutableSettings = true;

      settings = {
        effortLevel = "high";

        # Fullscreen is still opt-in for existing accounts and some terminals.
        tui = "fullscreen";

        # always a terminal frame for Ctrl+g: emacsclient-auto's display
        # sniffing misfires inside a multiplexer attached over SSH
        env.VISUAL = "emacsclient -t";

        # the Bash tool supports only bash and zsh; with fish as the login
        # shell it falls back to detection and picks zsh, whose glob, word
        # splitting and `=` expansion rules break bash-style commands
        env.CLAUDE_CODE_SHELL = "${pkgs.bashInteractive}/bin/bash";

        # omit every attribution Claude Code adds: the claude.ai session link,
        # the Co-Authored-By commit trailer and the "Generated with" PR line
        attribution = {
          sessionUrl = false;
          commit = "";
          pr = "";
        };

        permissions.defaultMode = "auto";
        skipAutoPermissionPrompt = true;
        editorMode = "vim";
        voiceEnabled = true;
        agentPushNotifEnabled = true;
        theme = if config.stylix.polarity == "dark" then "dark" else "light";
        statusLine = {
          type = "command";
          command = "${statuslineScript}";
        };

        hooks = tmuxStateHooks;
      };

      # worktrunk's Claude Code plugin, from the package's own source. It
      # also ships the worktrunk skill, namespaced as `worktrunk:worktrunk`,
      # so the shared copy is left out here: Claude Code links plugins and
      # skills into the same directory and requires unique names.
      plugins.worktrunk = "${pkgs.worktrunk.src}/plugins/worktrunk";

      skills = removeAttrs cfg.skills [ "worktrunk" ];
    };

  };
}
