# Writing and finance tools
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = with pkgs; [
    beancount
    beancount-language-server
    harper # harper-ls
    ltex-ls-plus
    markdown-oxide
    mpls
    rumdl
    kdlfmt
    hx-lsp
    poppler-utils # pdftoppm
    tex-fmt
    tectonic-unwrapped # LaTeX for latex/cv.tex, without the biber wrapper
  ];
}
