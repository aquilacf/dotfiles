# Rust stable (nixpkgs tracks the stable channel)
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home = {
    packages = with pkgs; [
      rustc
      cargo
      clippy
      rustfmt
      lld # ld.lld, for -C link-arg=-fuse-ld=lld
      rust-analyzer
    ];
    sessionPath = [ "$HOME/.cargo/bin" ];
  };
}
