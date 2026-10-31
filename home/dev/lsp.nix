# Language servers and formatters that are not tied to one language. Per-language servers
# (roslyn-ls, rust-analyzer, tofu-ls, sql-language-server) are added by the language files.
{ config, lib, pkgs, ... }:
let
  cfg = config.dev;
in
{
  options.dev.lsp.enable = lib.mkEnableOption "editor language servers and formatters";

  config = lib.mkIf (cfg.enable && cfg.lsp.enable) {
    home.packages = with pkgs; [
      bash-language-server
      shellcheck
      yaml-language-server
      vscode-langservers-extracted # html, css, json, eslint
      taplo
      dockerfile-language-server
      compose-language-service
      jinja-lsp
      superhtml
      tailwindcss-language-server
      commit-lsp
      forgelink-cli
    ];
  };
}
