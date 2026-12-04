# The time zone follows the location (System Settings > General > Date & Time > "Set time zone
# automatically using your current location"). Location Services must be on for it to work.
{ ... }:
{
  system.activationScripts.postActivation.text = ''
    /usr/bin/defaults write /Library/Preferences/com.apple.timezone.auto Active -bool true
  '';
}
