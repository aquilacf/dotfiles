### CONTRIBUTING — Guidelines for humans and AI agents

This document explains the repository structure, contribution rules and conventions. For agent-specific operating rules, see `AGENTS.md`. For an overview and getting started, see `README.md`.

### Repository structure (high level)
- `flake.nix`, `flake.lock` — inputs, `darwinConfigurations.{personal-macos,work-macos}` and `overlays.default`.
- `packages/` — packages missing from nixpkgs, exposed through `overlays.default`.
- `modules/<name>/` — one program per folder: `default.nix` (nix-darwin, with the Home Manager part under `home-manager.users.${config.system.primaryUser}`) next to its config files.
- `assets/` — standalone files: keys, images, sounds.
- `hosts/<name>/` — `default.nix` (user, imports), `configuration.nix` (which modules, host settings), `hardware.nix` (platform, Colima size). `hosts/*-nixos` are placeholders.
- `bin/` — POSIX `sh` helper scripts.
- `latex/` — LaTeX files (e.g., CV).

### Public repository and private files
- This repository is public. Do not commit secrets or sensitive data. Anything work-related (emails, account names, certificates, internal hosts) lives in the git-ignored `hosts/priv.work-macos`.
- `hosts/priv.work-macos` is the `priv-work-macos` flake input (an absolute `path:`), the only way a flake reads ignored files. It reaches shared modules through `self`. Its `nix-switch` re-locks it; before a bare `nix build`, run `nix flake update priv-work-macos` if it changed.
- Private files must be prefixed with `priv.`. They are ignored by Git via the root `.gitignore`.
- Exception policy for ignored files: only files prefixed `priv.` may be intentionally created/read/edited while ignored.
- Flakes only see tracked files: `git add` new files before building.

### Platform and paths
- Target platform is macOS on Apple Silicon.
- Avoid absolute paths in modules. Derive paths from `config.home.homeDirectory`, `config.system.primaryUser` and XDG variables.

### Nix conventions
- One module per program, named after it. A host selects a program by importing its module; there are no enable switches.
- Config files live next to their module, never referenced from `~/.config`.
- Comments explain decisions, not syntax.
- Verify with `nix build .#darwinConfigurations.<host>.system` before switching.

### Shell and scripting standards
- Interactive shell of choice: Zsh (configured in `modules/terminal/zsh.nix`)
- All repository scripts must be POSIX-compliant `sh` with shebang `#!/bin/sh` and valid `dash` syntax
- Do not add comments to shell scripts unless explicitly requested by the repository owner

### Scripts and their roles
- `bin/auto-retry.sh` — re-runs a command until it exits successfully.
- `bin/github_backup.sh` — backs up GitHub repositories.
- `bin/test_true_colours.sh` — renders a 24-bit color test pattern in the terminal.

### Editor and related rules
- Editor of choice is Mitos (`ms`). Its config, languages and theme live in `modules/mitos`.

### Multiplexer
- The multiplexer of choice is Zellij, configured in `modules/terminal` (`zellij.kdl`).

### Git and SSH
- SSH is configured to use the GPG SSH Agent. GPG is configured for a YubiKey.
- The SSH host alias `git.aquilafreitas.com` maps to `github.com` (see `modules/ssh`). Use that alias when applicable.
- Commits in `~/Projects/Personal` and `~/Projects/Business` are signed.

### Contribution workflow
- Keep changes minimal, focused, and human-ergonomic. Avoid over-engineering
- Build before switching; switch with `nix-switch`
- Review `git diff --cached` for anything work-related before committing
- For significant changes, document rationale in commit messages
- For agents: follow the planning, safety, and logging rules in `AGENTS.md`
