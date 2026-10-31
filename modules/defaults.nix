# macOS preferences
{ ... }:
{
  system.defaults = {
    finder.AppleShowAllExtensions = false;
    NSGlobalDomain.AppleInterfaceStyle = "Dark";

    WindowManager = {
      EnableStandardClickToShowDesktop = false; # "Only in Stage Manager"
      StandardHideDesktopIcons = false; # Show items on desktop
    };

    dock = {
      autohide = true;
      show-recents = false;
      mru-spaces = false; # keep Spaces in a fixed order instead of most-recently-used
      tilesize = 48;

      mineffect = "scale";
      orientation = "bottom";

      magnification = false;

      persistent-apps = [
        "/Applications/Nix Apps/Alacritty.app"
        "/Applications/Google Chrome.app"
        "/Applications/Slack.app"
        "/System/Applications/Music.app"
        "/System/Applications/System Settings.app"
      ];

      # Empty list removes extra pinned folders next to the Bin
      persistent-others = [ ];
    };
  };
}
