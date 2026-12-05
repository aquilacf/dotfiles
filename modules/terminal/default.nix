# Terminal: Alacritty (system-wide, so it shows up in /Applications/Nix Apps) launching into a
# zellij session, and Zsh (zsh.nix)
{ config, pkgs, ... }:
{
  imports = [ ./zsh.nix ];

  environment.systemPackages = [ pkgs.alacritty ];

  home-manager.users.${config.system.primaryUser} = {
    home.file.".terminfo".source = "${pkgs.alacritty.terminfo}/share/terminfo";
    home.packages = [
      pkgs.bash-language-server
      pkgs.shellcheck
      pkgs.kdlfmt # zellij.kdl
    ];

    xdg.configFile."alacritty/alacritty.toml".source = ./alacritty.toml;

    programs.zellij = {
      enable = true;
      extraConfig = builtins.readFile ./zellij.kdl;
      layouts.minimal = builtins.readFile ./zellij.minimal.kdl;
    };
  };
}
