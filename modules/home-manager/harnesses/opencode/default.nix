{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.harnesses;
  tmuxStatePlugin = pkgs.replaceVars ./tmux-state.ts {
    agentTmuxState = import ../tmux-state.nix { inherit config pkgs; };
  };
in
{
  config = lib.mkIf cfg.enable {
    # The built-in system theme inherits the terminal's ANSI palette, which
    # Stylix already manages, and preserves its foreground/background colors.
    stylix.targets.opencode.enable = false;

    programs.opencode = {
      enable = true;
      enableMcpIntegration = true;
      inherit (cfg) skills;

      settings = {
        plugin = [
          "${pkgs.worktrunk.src}/dev/opencode-plugin.ts"
          "${tmuxStatePlugin}"
        ];
      };

      # OpenCode 2 reads terminal settings from cli.json, not tui.json.
      cli.theme.name = "system";
    };
  };
}
