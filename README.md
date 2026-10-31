### dotfiles

Personal macOS configuration as a Nix flake (nix-darwin + Home Manager), for Apple Silicon and Intel Macs. This repository is public and avoids secrets.

### What it manages

- Terminal stack: Alacritty, zellij and Zsh (completion, autosuggestions, syntax highlighting)
- Mitos editor (config, languages, theme); the Steel scripts for Helix stay in `helix/`
- Git (commits signed with the YubiKey), GnuPG and SSH through the GPG agent
- Apps: Brave with privacy settings, WhatsApp, Open Design, and Homebrew casks declared in Nix
- Yggdrasil mesh network, started at boot
- Developer toolchains as options (`dev.*`): .NET, Rust, TypeScript, OpenTofu, SQL, their language servers, and Docker through Colima
- macOS defaults: Dock, keyboard, fixed Spaces order, automatic time zone
- Work tooling, imported à la carte from a separate work flake by `hosts/default` only

### Quick start

Prerequisites: macOS (Intel or Apple Silicon) and Nix from the [Determinate installer](https://install.determinate.systems).

First switch (installs `darwin-rebuild`):

```sh
nix run nix-darwin/master#darwin-rebuild -- switch --flake ~/Projects/Personal/dotfiles#default
```

Use `#intel` on an Intel Mac, after setting `user` in `hosts/intel/default.nix`.

Afterwards the shell has `nix-switch` (apply), `nix-update` (update inputs and apply) and `dotfiles` (cd here).

### Layout

- `flake.nix` — inputs and the two hosts (`default`: Apple Silicon on nixpkgs unstable; `intel`: the 26.05 release)
- `hosts/` — per-machine choices: user, enabled options, work imports
- `modules/` — nix-darwin (system) modules: base, macOS defaults, time zone, apps, yggdrasil
- `home/` — Home Manager modules: shell, git, gpg, ssh, terminal, editor, litellm, tools, `dev/`
- `pkgs/` — packages missing from nixpkgs
- `files/` — data files the modules read (zellij, zsh, gnupg, ssh, mitos)
- `bin/` — helper scripts; `harper/`, `helix/`, `latex/`, `tmux/`, `vscode/`, `opencode/` — configs not yet in Nix

### Notes

- The time zone follows the location: Location Services must be on.
- Brave must be closed during a switch for its settings to be applied.
- `hosts/default` needs access to the work flake; `hosts/intel` builds without it.
- SSH reaches GitHub through the `git.aquilafreitas.com` alias, which uses the YubiKey.

### Contributing

For repository rules and structure details, see `CONTRIBUTING.md`.

### Contact

Owner: Áquila Freitas — hi@aquilafreitas.com
