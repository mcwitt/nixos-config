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
      inherit (cfg) skills;

      settings = {
        agentMode = "auto";
        permissions.allow = [
          "read_file(*)"
          # The terminal sandbox does not expose this under read_file(*);
          # coreutils and nix-ld (venv Pythons) live here.
          "read_file(/run/current-system)"
          # GPU drivers (libcuda) for CUDA programs.
          "read_file(/run/opengl-driver)"
          # Git writes and signing need to leave the sandbox. Grant Git explicitly
          # so those commands can run when Auto review would ask for approval.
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

    # Upstream mutableSettings replaces declared arrays, which would drop
    # the grants that /permissions saves; the activation below keeps them.
    home.file.${settingsFile}.enable = lib.mkForce false;

    # Each skill used to be one directory link; the upstream skills option
    # links file by file at the same paths. Home Manager cannot replace a
    # directory link with a directory, and would try to write through the old
    # link into the store. Remove the stale links first. Drop this once every
    # host has activated a generation that includes it.
    home.activation.antigravitySkillDirectoryLinks = lib.hm.dag.entryBefore [ "checkLinkTargets" ] ''
      for link in "${config.home.homeDirectory}"/.gemini/antigravity-cli/skills/*; do
        if [ -L "$link" ] && [ -d "$link" ]; then
          run rm $VERBOSE_ARG "$link"
        fi
      done
    '';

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
