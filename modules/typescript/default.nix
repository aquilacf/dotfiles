# TypeScript, Node.js and the web language servers
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = with pkgs; [
    nodejs # npm, also needed by `aws codeartifact login --tool npm`
    typescript
    vscode-langservers-extracted # html, css, json, eslint
    superhtml
    tailwindcss-language-server
  ];
}
