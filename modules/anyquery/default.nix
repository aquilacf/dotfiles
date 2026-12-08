# Anyquery: SQL query engine for apps, files and APIs. Not in nixpkgs, so it is built in packages/anyquery.
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = [ pkgs.anyquery ];
}
