# TypeScript and Node.js
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home.packages = [
    pkgs.nodejs # npm, also needed by `aws codeartifact login --tool npm`
    pkgs.typescript
  ];
}
