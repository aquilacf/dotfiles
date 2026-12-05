# Beancount plain-text accounting and its language server
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = with pkgs; [
    beancount
    beancount-language-server
  ];
}
