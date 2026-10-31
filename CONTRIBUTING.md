### CONTRIBUTING — Guidelines for humans and AI agents

This document explains the repository structure, contribution rules and conventions. For agent-specific operating rules, see `AGENTS.md`. For an overview and getting started, see `README.md`.

### Repository structure (high level)
- `flake.nix`, `flake.lock` — inputs and the `darwinConfigurations` (`default`, `intel`).
- `lib/mkHost.nix` — builds a host; picks the unstable or the 26.05 input set by architecture.
- `hosts/` — one folder per machine: user, enabled options, imports from the work flake.
- `modules/` — nix-darwin (system) modules.
- `home/` — Home Manager modules; `home/dev/` holds the optional toolchains, language servers and Docker.
- `pkgs/` — packages missing from nixpkgs, exposed through `overlays.default`.
- `files/` — data files read by the modules (zellij, zsh, gnupg, ssh, mitos).
- `bin/` — POSIX `sh` helper scripts.
- `harper/` — Harper grammar checker source submodule in `harper/src`.
- `helix/` — Steel scripts, snippets and plugins for Helix (not managed by Nix).
- `latex/` — LaTeX files (e.g., CV).
- `tmux/`, `vscode/`, `opencode/` — configs not yet migrated to Nix.

### Public repository and private files
- This repository is public. Do not commit secrets or sensitive data. Anything work-related (emails, account names, certificates, internal hosts) lives in the work flake and is only referenced through its options.
- Private files must be prefixed with `priv.`. They are ignored by Git via the root `.gitignore`.
- Exception policy for ignored files: only files prefixed `priv.` may be intentionally created/read/edited while ignored.
- Flakes only see tracked files: `git add` new files before building.

### Platform and paths
- Target platform is macOS (Intel and Apple Silicon). Intel Macs stay on the 26.05 release because nixpkgs unstable dropped `x86_64-darwin`; add a Homebrew fallback in `hosts/intel` for anything that stops building there.
- Avoid absolute paths in modules. Derive paths from `config.home.homeDirectory`, `config.system.primaryUser` and XDG variables.

### Nix conventions
- One module per concern, named after it. Optional things are options (`dev.*`, `litellm.*`, `personalTools.enable`) set in `hosts/`.
- Data files go in `files/`, never referenced from `~/.config`.
- `home/dev/` is duplicated in the work flake; keep both trees the same shape so they stay diffable.
- Comments explain decisions, not syntax.
- Verify with `nix build .#darwinConfigurations.default.system` before switching; `nix eval .#darwinConfigurations.intel.system.drvPath` checks the Intel host.

### Shell and scripting standards
- Interactive shell of choice: Zsh (configured in `home/shell.nix`)
- All repository scripts must be POSIX-compliant `sh` with shebang `#!/bin/sh` and valid `dash` syntax
- Do not add comments to shell scripts unless explicitly requested by the repository owner

### Submodules
The repository uses one Git submodule, `harper/src` (Harper upstream source).

```sh
git clone --recurse-submodules <repo-url>
git submodule update --init --recursive
git submodule update --recursive --remote   # move to the latest upstream commits
```

### Scripts and their roles
- `bin/auto-retry.sh` — re-runs a command until it exits successfully.
- `bin/github_backup.sh` — backs up GitHub repositories.
- `bin/test_true_colours.sh` — renders a 24-bit color test pattern in the terminal.

### Editor and related rules
- Editor of choice is Mitos (`ms`). Its config, languages and theme live in `files/mitos/` and are linked by `home/editor.nix`.
- Steel scripts under `helix/` target the Helix runtime and are kept as they are.

### Multiplexer
- The multiplexer of choice is Zellij, configured in `home/terminal.nix` and `files/zellij/extra.kdl`.

### Git and SSH
- SSH is configured to use the GPG SSH Agent. GPG is configured for a YubiKey.
- The SSH host alias `git.aquilafreitas.com` maps to `github.com` (see `home/ssh.nix`). Use that alias when applicable.
- Commits in `~/Projects/Personal` and `~/Projects/Business` are signed.

### Contribution workflow
- Keep changes minimal, focused, and human-ergonomic. Avoid over-engineering
- Build before switching; switch with `nix-switch`
- Review `git diff --cached` for anything work-related before committing
- For significant changes, document rationale in commit messages
- For agents: follow the planning, safety, and logging rules in `AGENTS.md`
