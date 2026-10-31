# Nix, the user, Home Manager, fonts and a fully declarative Homebrew
{ config, pkgs, ... }:
let
  user = config.system.primaryUser;
in
{
  nix.enable = false; # Determinate Nix manages itself
  system.stateVersion = 5;
  nixpkgs.config.allowUnfree = true;
  users.users.${user}.home = "/Users/${user}";

  programs.zsh = {
    enable = true;
    enableCompletion = false; # Home Manager runs a cached compinit instead (home/shell.nix)
  };
  environment.enableAllTerminfo = true;

  # Fonts must go in fonts.packages; nix-darwin links them into /Library/Fonts/Nix Fonts
  fonts.packages = [ pkgs.nerd-fonts.commit-mono ];

  home-manager = {
    useGlobalPkgs = true;
    useUserPackages = true;
    users.${user}.imports = [ ../home ];
  };

  nix-homebrew = {
    enable = true;
    inherit user;
    autoMigrate = true;
    mutableTaps = false; # taps come from flake inputs only
  };

  homebrew = {
    enable = true;
    onActivation = {
      autoUpdate = false; # speeds up rebuilds
      cleanup = "zap"; # uninstalls anything not listed
    };
    caskArgs.appdir = "/Users/${user}/Applications";
    taps = builtins.attrNames config.nix-homebrew.taps;
  };
}
