{ pkgs, ... }:
{
  imports = [
    ./shell.nix
    ./git.nix
    ./gpg.nix
    ./ssh.nix
    ./terminal.nix
    ./editor.nix
    ./litellm.nix
    ./tools.nix
    ./dev
  ];

  home.stateVersion = "24.05";
  home.packages = [ pkgs.claude-code ];
  home.sessionVariables.LANG = "en_GB.UTF-8";
  home.file.".hushlogin".text = "";
  xdg.enable = true; # exports XDG_{CONFIG,CACHE,DATA,STATE}_HOME
}
