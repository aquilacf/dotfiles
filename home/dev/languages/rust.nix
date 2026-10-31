# Rust stable (nixpkgs tracks the stable channel)
{ config, lib, pkgs, ... }:
let
  cfg = config.dev;
  enabled = cfg.enable && builtins.elem "rust" cfg.languages;
in
{
  config = lib.mkIf enabled {
    home.packages =
      with pkgs;
      [
        rustc
        cargo
        clippy
        rustfmt
      ]
      ++ lib.optional cfg.lsp.enable rust-analyzer;
    home.sessionPath = [ "$HOME/.cargo/bin" ];
  };
}
