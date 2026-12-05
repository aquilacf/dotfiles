# Markdown: language server, preview, linter, and the harper and LTeX+ prose checkers
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = with pkgs; [
    harper # harper-ls
    ltex-ls-plus
    markdown-oxide
    mpls
    rumdl
  ];
}
