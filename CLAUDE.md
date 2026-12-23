# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

- `just launchd` is for the work laptop only; it is deliberately not part of `just all`.
- AeroSpace is configured as an i3 equivalent, with Dvorak-optimized keybindings (hjkl → jkl;).
- `configs/claude/.claude/CLAUDE.md` holds the global instructions that apply to all projects.
- Per-project instructions go in each project's own `CLAUDE.md` file, not in this dotfiles config.

## Claude Code skills and settings

Skills for work at Chainguard, and `jml-voice`, live in `jml/claude` in chainguard-sandbox/sandbox-of-power. That directory is a Stow package too: its `just claude` links them into `~/.claude/skills` beside the ones from this repo.

`~/.claude/settings.json` is not stowed. `just claude-settings` (run by `just claude`) builds it as a real file by merging three layers, later ones winning; lists under `permissions` combine:
1. the live file, which Claude Code edits itself
2. `claude-settings/base.json` - tracked user preferences: model choice, enabled plugins, hooks, and command permissions
3. `~/.claude/settings.private.json` - untracked, for settings that must stay out of this public repo, such as `autoMode`

Claude Code reads `autoMode` only from `~/.claude/settings.json`, so the private overlay has to be merged in rather than kept as a file Claude Code reads. To move Claude Code's own edits back into a layer, use the `export-settings` skill. Never edit `~/.claude/settings.json` expecting the change to reach this repo. Run `just test` after changing `claude-settings/`.

**Permission philosophy:** The settings pre-approve read-only operations for common tools (gcloud, gh, gsutil, bq, terraform) while explicitly denying dangerous operations like `terraform apply -auto-approve`.
