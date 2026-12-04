# Claude Code
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = [ pkgs.claude-code ];
}
