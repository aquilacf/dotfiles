# Beancount plain-text accounting, its language server, and rustledger
{ config, pkgs, rustledger, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = with pkgs; [
    beancount
    beancount-language-server
    rustledger.packages.${pkgs.stdenv.hostPlatform.system}.default
  ];
}
