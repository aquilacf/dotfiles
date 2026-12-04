{ pkgs, self, ... }:
{
  imports = map (m: "${self}/modules/${m}") [
    "base"
    "macos-defaults"
    "timezone"
    "zsh"
    "git"
    "gpg"
    "ssh"
    "terminal"
    "mitos"
    "brave"
    "apps"
    "yggdrasil"
    "natively"
    "claude-code"
    "writing-tools"
    "docker"
    "lsp"
    "dotnet"
    "rust"
    "typescript"
    "terraform"
    "sql"
  ];

  # NixOS VM (QEMU backend, so the YubiKey can be passed through over USB)
  environment.systemPackages = [ pkgs.utm ];
}
