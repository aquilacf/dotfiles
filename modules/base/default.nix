# Nix, the user, Home Manager, fonts and a fully declarative Homebrew
{ config, pkgs, inputs, self, ... }:
let
  user = config.system.primaryUser;
in
{
  imports = [
    inputs.home-manager.darwinModules.home-manager
    inputs.nix-homebrew.darwinModules.nix-homebrew
  ];

  nix.enable = false; # Determinate Nix manages itself
  system.stateVersion = 5;
  nixpkgs.config.allowUnfree = true;
  nixpkgs.overlays = [ self.overlays.default ];
  users.users.${user}.home = "/Users/${user}";

  programs.zsh = {
    enable = true;
    enableCompletion = false; # Home Manager runs a cached compinit instead (modules/terminal/zsh.nix)
  };
  environment.enableAllTerminfo = true;

  # Fonts must go in fonts.packages; nix-darwin links them into /Library/Fonts/Nix Fonts
  fonts.packages = [ pkgs.nerd-fonts.commit-mono ];

  home-manager = {
    useGlobalPkgs = true;
    useUserPackages = true;
    users.${user} = {
      home.stateVersion = "24.05";
      home.sessionVariables.LANG = "en_GB.UTF-8";
      home.file.".hushlogin".text = "";
      xdg.enable = true; # exports XDG_{CONFIG,CACHE,DATA,STATE}_HOME
    };
  };

  nix-homebrew = {
    enable = true;
    inherit user;
    autoMigrate = true;
    mutableTaps = false; # taps come from flake inputs only
    taps = {
      "homebrew/homebrew-core" = inputs.homebrew-core;
      "homebrew/homebrew-cask" = inputs.homebrew-cask;
      "homebrew/homebrew-bundle" = inputs.homebrew-bundle;
    };
  };

  homebrew = {
    enable = true;
    onActivation = {
      autoUpdate = false; # speeds up rebuilds
      upgrade = true;
      cleanup = "zap"; # uninstalls anything not listed
    };
    caskArgs.appdir = "/Users/${user}/Applications";
    taps = builtins.attrNames config.nix-homebrew.taps;
  };
}
