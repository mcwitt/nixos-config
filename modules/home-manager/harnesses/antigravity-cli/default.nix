{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.harnesses;
  settingsFile = ".gemini/antigravity-cli/settings.json";
in
{
  config = lib.mkIf cfg.enable {
    programs.antigravity-cli = {
      enable = true;
      package = import ./tmux-state.nix {
        inherit config pkgs;
        package = pkgs.llm-agents.antigravity-cli;
      };
      enableMcpIntegration = true;

      settings = {
        agentMode = "auto";
        permissions.allow = [
          "read_file(*)"
          # The terminal sandbox does not expose this under read_file(*);
          # coreutils and nix-ld (venv Pythons) live here.
          "read_file(/run/current-system)"
          # GPU drivers (libcuda) for CUDA programs.
          "read_file(/run/opengl-driver)"
          # The sandbox mounts .git read-only and cannot read the signing key,
          # and Auto mode prompts for every command that leaves the sandbox.
          "command(git)"
        ];
        # Never spend separately purchased AI credits without an explicit opt-in.
        useG1Credits = false;
      };

      # The system prompt says to try every command sandboxed first "unless
      # mentioned otherwise"; without this, each git write runs twice.
      context.GEMINI = ''
        ## Git in the terminal sandbox

        The terminal sandbox mounts `.git` read-only and cannot reach the commit signing key, so git commands that write to the repository always fail inside it. Run them with `BypassSandbox: true` on the first try: add, commit, switch, checkout, branch changes, merge, rebase, reset, stash, tag, fetch, pull, push, worktree. Run read-only git commands (status, diff, log, show) inside the sandbox.
      '';
    };

    # home-manager release-26.05 still uses the former
    # ~/.gemini/config/skills path. Current Antigravity CLI releases discover
    # their global skills here; this can move back to the upstream `skills`
    # option once an equivalent fix to home-manager commit 34dd288e reaches the
    # release branch.
    home.file =
      lib.mapAttrs' (
        name: source:
        lib.nameValuePair ".gemini/antigravity-cli/skills/${name}" {
          inherit source;
        }
      ) cfg.skills
      // {
        ${settingsFile}.enable = lib.mkForce false;
      };

    # Antigravity persists changes made through /config to settings.json. Merge
    # the declarative keys into a writable copy so those runtime preferences
    # survive subsequent home-manager activations.
    home.activation.antigravityWritableSettings = lib.hm.dag.entryAfter [ "writeBoundary" ] ''
      target="${config.home.homeDirectory}/${settingsFile}"
      run mkdir -p "$(dirname "$target")"
      tmp="$(${lib.getExe' pkgs.coreutils "mktemp"})"
      if [ -e "$target" ]; then
        # Object multiplication replaces arrays. Keep grants saved by /permissions.
        ${lib.getExe pkgs.jq} -s '
          .[0] as $saved | .[1] as $managed | ($saved * $managed)
          | .permissions.allow = (($saved.permissions.allow // []) + $managed.permissions.allow | unique)
        ' \
          "$target" ${config.home.file.${settingsFile}.source} > "$tmp"
      else
        cp ${config.home.file.${settingsFile}.source} "$tmp"
      fi
      run install -m600 "$tmp" "$target"
      rm -f "$tmp"
    '';
  };
}
