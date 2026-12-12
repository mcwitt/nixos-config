# AGENTS.md

This file provides guidance to AI coding agents (Claude Code, Codex CLI, Aider, etc.) when working with code in this repository. It follows the [agents.md](https://agents.md/) convention. `CLAUDE.md` is a symlink to this file.

## Overview

Personal NixOS configurations and nixpkgs overlays. Flake-based, multi-host.

## Build and Development Commands

### Testing Changes
```bash
# Check flake evaluates and run pre-commit checks
nix flake check

# Build a specific NixOS configuration
nixos-rebuild build --flake .#<hostname>
```

### Applying Changes

**Do not deploy or switch any host from this repository.** The deployed hosts are built from a downstream private flake, which extends these configurations with secrets, keys and private modules (see [The private config](#the-private-config)). A `nixos-rebuild switch` or `./deploy.sh` from here activates a system without them and removes them from the running host.

To deploy a change made here: push it to `main`, update the `nixos-config` input in the private flake, and deploy from there as its `AGENTS.md` describes. Building here (`nix flake check`, `nixos-rebuild build`) is safe and is the way to test a change before pushing.

### Development
```bash
# Enter dev shell (sets up the pre-commit hook)
nix develop

# Format Nix files manually (the pre-commit hook does this on commit)
nixfmt <file.nix>
```

## Architecture

The repo is laid out roughly as `flake.nix` + `modules/` (reusable NixOS / home-manager modules) + `hosts/` (per-host configs) + `overlay/` + `packages/`. Browse those directories for the concrete shape — what follows is just the non-obvious patterns.

### Profiles system (opt-in)

Hosts don't import modules directly; they enable feature bundles via `profiles.<name>.enable = true;`. Both the NixOS side (`modules/nixos/profiles/`) and the home-manager side (`modules/home-manager/profiles/`) define their own set under the `profiles.*` namespace. Read those directories to see what's available — each profile is a single `default.nix` that declares its own `mkEnableOption`.

Hosts compose profiles in `flake.nix` under their `nixosConfigurations.<host>` entry; the home-manager profiles are set under `home-manager.users.<user>.profiles`.

### Host wiring

Two patterns, visible in `flake.nix`:

- **`self.lib.makeNixosSystem`** (golem, karakuri, satori): helper that wires home-manager, overlays, stylix, and the default modules. Use this for any new desktop host.
- **`nixpkgs.lib.nixosSystem` directly** (hestia): used when a host needs to skip home-manager. Shared-server host definitions are maintained separately and are not deployment outputs of this flake. Reusable public modules and packages remain here.

### The private config

A private downstream flake, `nixos-config-private`, pins this repository as its `nixos-config` input and extends the public host configurations via `overrideNixosSystem` / `.override`. Its checkout location varies by machine; ask the user if it is not known. Before deleting anything that looks unused (overlay entries, profile options, package definitions), grep its checkout:

```bash
grep -r "<symbol>" <private-checkout>/
```

## Periodic Maintenance

These are the non-obvious things that need attention over time. The code can't tell you when they've gone stale.

### Agent package updates

Update `llm-agents` with `nix flake update llm-agents`. Keep its own upstream
`nixpkgs-unstable` pin: making it follow this flake's stable nixpkgs breaks
packages that require newer helpers (for example, `installAgentSkills`). The
local overlay exposes upstream packages unchanged so they can use Numtide's
binary cache. Do not replace this with `overlays.shared-nixpkgs`, which builds
against the consumer's package set. Updating only this repository's revision in
a downstream flake does not advance `llm-agents` beyond the revision locked
here; update this lock first.

### Stale overrides in the overlay

- **Home Assistant custom components** (under `packages/servers/home-assistant/`): check upstream releases with `gh release list --repo <owner/repo> --limit 1`, and check whether nixpkgs has started packaging the component (`home-assistant-custom-components.<name>`); `eero` was dropped in favor of the nixpkgs package that way.
- **`scheduler-card` must match the consuming Home Assistant version.** It now comes from nixpkgs (4.0.20 in nixos-26.11, which requires Home Assistant ≥ 2026.10.0; 26.11 ships 2026.11.x). Each release's `hacs.json` declares its minimum Home Assistant; a newer card on an older core can render schedule popups unusable (upstream issue nielsfaber/scheduler-card#1130). If a consumer needs a card version other than the one in its nixpkgs, reintroduce a local package (see git history for the former `custom-lovelace-modules/scheduler-card`, which needed a regenerated `package-lock.json`) and compare its `hacs.json` minimum with Home Assistant evaluated from that consumer's package set.
- **`magicattr`** (`packages/development/python-modules/magicattr/`): not in nixpkgs. Check periodically with `nix eval 'nixpkgs#python3Packages.magicattr.version'` to see if it's been upstreamed.

### Useful version-checking commands

```bash
# Latest version of a package in nixpkgs (will fail at build time if our override is stale)
nix eval --raw 'nixpkgs#python3Packages.<pkg>.version'

# Latest GitHub release
gh release list --repo <owner/repo> --limit 1

# Prefetch a fetchFromGitHub source hash
nix store prefetch-file --json --hash-type sha256 "https://github.com/<owner>/<repo>/archive/refs/tags/<tag>.tar.gz"

# Prefetch a PyPI source hash
nix store prefetch-file --json --hash-type sha256 "https://files.pythonhosted.org/packages/source/<first-letter>/<pkg>/<pkg>-<version>.tar.gz"
```

### Emacs workarounds to retire eventually

- **`org-latex-preview`** (`modules/home-manager/profiles/base/emacs/org-latex-preview.nix`): pulls org-mode from the tecosaur fork (`code.tecosaur.net/tec/org-mode`, `dev` branch) for the org-latex-preview overhaul. The module is currently disabled (commented out of the imports in `emacs/default.nix`). `lisp/org-latex-preview.el` is on org-mode `main` for the unreleased Org 10.0, but no 9.8.x release carries it (see the [org-mode mailing list thread](https://list.orgmode.org/orgmode/87lek2up0w.fsf@tec.tecosaur.net/)). When an Org release with it reaches ELPA, drop the fork override and keep just the `usePackage.org` config. To bump the fork: `nix-prefetch-git --url https://code.tecosaur.net/tec/org-mode.git --rev dev --quiet`.
- **`citar` + native-comp**: previously needed `packageQuickstart = lib.mkForce false` plus `(package-activate-all)` in the prelude due to a `citar-indicator` type error. Workaround removed; if it comes back, see git history.
- **`lexical-binding` cookie in the generated init wrappers**: previously `lib.mkForce`-overrode `~/.emacs.d/early-init.el` and `init.el` to add the cookie Emacs 31 warns about. Workaround removed: the `home.file` block of `hm-modules/emacs-init.nix` in `nurNoPkgs.repos.rycee` now emits it; if the warning comes back, see git history.

### Home-manager modules to adopt when upstreamed

- **Shared agent skills** — home-manager PR [#9247](https://github.com/nix-community/home-manager/pull/9247) (`agent-skills`, a shared skills module) was closed unmerged; release-26.11 has no shared module. Keep the `harnesses.skills` option in `modules/home-manager/harnesses/`: it feeds each harness's own `programs.<harness>.skills` (Claude Code, Codex, Antigravity, OpenCode). Claude Code leaves out `worktrunk`, which its worktrunk plugin ships. Pi's module has no skills option yet, so pi skills and extensions are still `home.file` links under `~/.pi/agent/`; track PR [#9838](https://github.com/nix-community/home-manager/pull/9838) (`pi-coding-agent: add skills option`) and move pi skills to it when it lands. Watch for a new shared-skills PR: `gh pr list --repo nix-community/home-manager --state all --search 'skills in:title'`.
- **Writable harness settings** — Claude Code, Codex and pi use the release-26.11 `programs.<harness>.mutableSettings`: activation merges the declared keys into the writable file (`$dynamic * $static`), so keys the harness wrote at runtime persist, declared keys win, declared arrays replace saved ones, and a key removed from the configuration stays in the file until deleted by hand. Three local pieces remain. Codex: `codexHookTrust` merges the computed hook trust records into `config.toml` after Home Manager's merge, because they are computed from `programs.codex.settings.hooks` and cannot be set there. Pi: `piDropStorePackages` removes store-path packages before the merge, because upstream matches local packages by path and would keep a vendored package's former store path. Antigravity: the local `antigravityWritableSettings` activation stays instead of upstream `mutableSettings`, which would replace the grants saved by `/permissions` with the declared `permissions.allow`; the local merge keeps their union. Drop it if upstream gains a union merge for permission lists. OpenCode keeps immutable files; its upstream `mutableSettings` moves the declared layer to `OPENCODE_CONFIG` environment variables instead.

### bud harness adapters

`bud` (`packages/development/misc/bud`) builds every harness command line itself, in `src/adapter.rs`. When a harness bump renames or drops a launch, resume, model or effort flag, `bud launch` fails with the harness's own error: fix the adapter, not the skill. After bumping a harness, check it once against the real CLI, in a scratch directory; the flake check uses stub agents and cannot catch flag changes:

1. `bud launch t --harness <h> --brief <file with "say hi">`: the agent starts with the brief, and `bud peek t` shows the answer. `bud ls` shows STATE `working` during the turn and `done` after it.
2. `--skill <s>`: the brief runs skill `<s>` (for OpenCode, the `/command` is typed after start).
3. `bud send t "say bye"`, then `bud close t` and `bud resume t`: the conversation continues.
4. In Claude Code and Codex, `/compact` in a parent: the conversation shows the bud reminder.

### Antigravity tmux state

`modules/home-manager/harnesses/antigravity-cli/tmux-state.nix` reads `agy`'s terminal status reports (OSC 7501, forced on with `AGY_CLI_OSC7501=on`) to set `@agent_state`; the flake check feeds the watcher synthetic reports and cannot catch a change in the CLI. After bumping `agy`, start it in tmux and check that `tmux show -pv @agent_state` in its pane follows a turn and a permission prompt. Drop the watcher for hooks if `agy` gains one for permission prompts (see `/hooks` and the changelog).

### Vendored pi packages

`modules/home-manager/harnesses/pi/packages.nix` pins third-party pi packages as store paths instead of `pi install`ing them. Bump each by hand, and check the result loads in `pi` (a broken extension shows a load error at startup):

- **pi-automode** (`czottmann/pi-automode`): pinned to a release tag. Check `gh release list --repo czottmann/pi-automode --limit 1`. When bumping, compare the `unbash` version in its `package.json` with the vendored tarball, and update both.
- **pi-claude-code** (`earendil-works/pi-claude-code`): no releases yet, so pinned to a `main` commit. It drives `claude -p` through Claude Code's internal stream-json protocol, so a Claude Code bump can break it; recheck it after updating `claude-code`. It keeps Claude usage on the subscription only while Anthropic counts `claude -p` against plan limits; check that policy before relying on it.

### TODO audit

```bash
grep -rn 'TODO\|FIXME\|HACK\|XXX' --include='*.nix' --include='*.el' .
```

### worktrunk + harness plugins

`pkgs.worktrunk` provides the `wt` CLI, the Claude Code plugin
(`${pkgs.worktrunk.src}/plugins/worktrunk`, which also ships the `worktrunk`
and `wt-switch-create` skills), the shared `worktrunk` skill
(`${pkgs.worktrunk.src}/skills/worktrunk`), the OpenCode activity plugin
(`${pkgs.worktrunk.src}/dev/opencode-plugin.ts`) and the pi activity extension
(`${pkgs.worktrunk.src}/dev/pi-extension.ts`). All integrations are sourced
from the package's own `src`, so they cannot skew from the binary — bump
them together by bumping nixpkgs.

- Check the packaged version: `nix eval --raw 'nixpkgs#worktrunk.version'`.
- On a major bump, re-verify the paths above. Since 0.83 the repository root
  holds only a marketplace manifest (`.claude-plugin/marketplace.json`); the
  plugin itself is `plugins/worktrunk/.claude-plugin/plugin.json`. If it
  moves, repoint `plugins.worktrunk` in
  `modules/home-manager/harnesses/claude-code/default.nix`.
- worktree path template and lifecycle hooks live in
  `modules/home-manager/profiles/base/worktrunk.nix` (read-only at
  `~/.config/worktrunk/config.toml` — edit the Nix module, not the file).

## Conventions

- Package upgrade commit subjects: `<package-path>: <old-version> -> <new-version>` (e.g. `python3Packages.gehomesdk: 2025.11.5 -> 2026.2.0`).
- Risky or potentially-reverted changes (workaround removals, fork bumps) go in their own commit for easy rollback.
- Pre-commit hook is `nixfmt-rfc-style`; `hardware-configuration.nix` is excluded.
