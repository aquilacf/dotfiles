# SQL formatter and language server
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = [
    pkgs.sql-formatter
    pkgs.sql-language-server
  ];
}
