# Language servers and formatters that are not tied to one language. Per-language servers
# (roslyn-ls, rust-analyzer, tofu-ls, sql-language-server) come with the language modules.
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = with pkgs; [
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
    texlab
    commit-lsp
    forgelink-cli
  ];
}
