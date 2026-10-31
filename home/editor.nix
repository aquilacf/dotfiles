# Mitos editor (installed in modules/apps.nix): config, languages and the "custom" theme
{ ... }:
{
  xdg.configFile = {
    "mitos/config.toml".source = ../files/mitos/config.toml;
    "mitos/languages.toml".source = ../files/mitos/languages.toml;
    "mitos/themes/custom.toml".source = ../files/mitos/themes/custom.toml;
  };
}
