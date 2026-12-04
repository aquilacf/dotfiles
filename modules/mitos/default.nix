# Mitos editor: config, languages and the "custom" theme
{ config, pkgs, mitos, ... }:
{
  environment.systemPackages = [ mitos.packages.${pkgs.stdenv.hostPlatform.system}.default ];

  home-manager.users.${config.system.primaryUser}.xdg.configFile = {
    "mitos/config.toml".source = ./config.toml;
    "mitos/languages.toml".source = ./languages.toml;
    "mitos/themes/custom.toml".source = ./themes/custom.toml;
  };
}
