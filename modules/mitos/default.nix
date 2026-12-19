# Mitos editor: config, languages, snippets, the "custom" theme, the hx-lsp snippets server and
# language servers for formats not owned by another module (YAML, TOML, Jinja)
{ config, pkgs, mitos, ... }:
{
  environment.systemPackages = [ mitos.packages.${pkgs.stdenv.hostPlatform.system}.default ];

  home-manager.users.${config.system.primaryUser} = {
    home.packages = with pkgs; [
      yaml-language-server
      taplo
      jinja-lsp
      hx-lsp
    ];

    xdg.configFile = {
      "mitos/config.toml".source = ./config.toml;
      "mitos/languages.toml".source = ./languages.toml;
      "mitos/themes/custom.toml".source = ./themes/custom.toml;
      "mitos/snippets/markdown.toml".source = ./snippets/markdown.toml;
      "mitos/snippets/c-sharp.toml".source = ./snippets/c-sharp.toml;
    };
  };
}
