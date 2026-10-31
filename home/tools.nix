# Writing and finance tools
{ config, lib, pkgs, ... }:
{
  options.personalTools.enable = lib.mkEnableOption "beancount, harper and the other personal editor tools";

  config = lib.mkIf config.personalTools.enable {
    home.packages = with pkgs; [
      beancount
      beancount-language-server
      harper # harper-ls
      ltex-ls-plus
      markdown-oxide
      mpls
      rumdl
      kdlfmt
      hx-lsp
    ];
  };
}
