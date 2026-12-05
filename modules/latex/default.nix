# LaTeX: compiler, formatter, language server and PDF rendering
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = with pkgs; [
    tectonic-unwrapped # LaTeX for assets/cv.tex, without the biber wrapper
    tex-fmt
    texlab
    poppler-utils # pdftoppm
  ];
}
