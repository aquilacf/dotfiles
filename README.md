### dotfiles

Personal macOS configuration as a Nix flake (nix-darwin + Home Manager), for Apple Silicon Macs. This repository is public and avoids secrets.

### What it manages

- Terminal stack: Alacritty, zellij and Zsh (completion, autosuggestions, syntax highlighting)
- Mitos editor (config, languages, theme)
- Git (commits signed with the YubiKey), GnuPG and SSH through the GPG agent
- Apps: Brave with privacy settings, WhatsApp, Open Design, and Homebrew casks declared in Nix
- Yggdrasil mesh network, started at boot
- Developer toolchains: .NET, Rust, TypeScript, OpenTofu, SQL, their language servers, and Docker through Colima
- macOS defaults: Dock, keyboard, fixed Spaces order, automatic time zone

### Quick start

Prerequisites: an Apple Silicon Mac and Nix from the [Determinate installer](https://install.determinate.systems).

First switch (installs `darwin-rebuild`):

```sh
nix run nix-darwin/master#darwin-rebuild -- switch --flake ~/Projects/Personal/dotfiles#personal-macos
```

Afterwards: `sudo darwin-rebuild switch --flake ~/Projects/Personal/dotfiles#personal-macos` applies changes, `nix flake update --flake ~/Projects/Personal/dotfiles` updates inputs, and `dotfiles` cds here.

### Layout

- `flake.nix` — inputs, the `personal-macos` host, `lib.mkHost` for hosts defined in other flakes, and the packages overlay
- `packages/` — packages missing from nixpkgs
- `modules/<name>/` — one program each: its nix-darwin and Home Manager settings next to its config files
- `assets/` — standalone files (keys, images, sounds)
- `hosts/<name>/` — `default.nix` (user, imports), `configuration.nix` (modules and host settings), `hardware.nix` (platform, machine-sized values); `*-nixos` are placeholders
- `bin/` — helper scripts; `latex/` — CV sources

### Notes

- The time zone follows the location: Location Services must be on.
- Brave must be closed during a switch for its settings to be applied.
- SSH reaches GitHub through the `git.aquilafreitas.com` alias, which uses the YubiKey.

### Contributing

For repository rules and structure details, see `CONTRIBUTING.md`.

### Contact

Owner: Áquila Freitas — hi@aquilafreitas.com
