# macOS preferences, and Mac Mouse Fix for the mouse
{ ... }:
{
  system.startup.chime = false;

  system.defaults = {
    finder.AppleShowAllExtensions = false;
    NSGlobalDomain = {
      AppleInterfaceStyle = "Dark";
      KeyRepeat = 2;
      InitialKeyRepeat = 15;
      ApplePressAndHoldEnabled = false; # key repeat instead of the accent popup
    };
    CustomUserPreferences."com.apple.TimeMachine".DoNotOfferNewDisksForBackup = true;

    WindowManager = {
      EnableStandardClickToShowDesktop = false; # "Only in Stage Manager"
      StandardHideDesktopIcons = false; # Show items on desktop
    };

    dock = {
      autohide = true;
      autohide-time-modifier = 0.5;
      show-recents = false;
      mru-spaces = false; # keep Spaces in a fixed order instead of most-recently-used
      tilesize = 48;

      mineffect = "scale";
      minimize-to-application = true; # "Minimise windows into application icon"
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

  homebrew.casks = [ "mac-mouse-fix@2" ];
}
