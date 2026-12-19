{ pkgs, self, ... }:
{
  imports = map (m: "${self}/modules/${m}") [
    "base"
    "macos-defaults"
    "timezone"
    "git"
    "gpg"
    "ssh"
    "terminal"
    "mitos"
    "brave"
    "appcleaner"
    "postman"
    "anyquery"
    "open-design"
    "yggdrasil"
    "natively"
    "claude-code"
    "omp"
    "beancount"
    "markdown"
    "latex"
    "docker"
    "dotnet"
    "rust"
    "typescript"
    "terraform"
    "sql"
    "tabularis"
  ];

  # NixOS VM (QEMU backend, so the YubiKey can be passed through over USB)
  environment.systemPackages = [ pkgs.utm ];
}
