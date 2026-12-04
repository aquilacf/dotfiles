# Desktop apps that need no configuration
{ pkgs, ... }:
{
  environment.systemPackages = [
    pkgs.whatsapp-for-mac
    pkgs.appcleaner
    pkgs.postman
  ];

  homebrew.casks = [
    "mac-mouse-fix@2"
    "open-design" # not in nixpkgs
  ];
}
