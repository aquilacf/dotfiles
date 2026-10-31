# Desktop apps: terminal, editor, browser and messaging
{ config, pkgs, mitos, ... }:
let
  user = config.system.primaryUser;

  # --- Brave ---
  # Mostly https://www.privacyguides.org/en/desktop-browsers/#brave, as profile prefs (pref
  # names from brave-core). Merged into the profile on switch, not policies, since
  # /Library/Managed Preferences belongs to Jamf. Not enforced, and Brave overwrites these
  # files on exit, so it must be closed during the switch.
  # Content settings: 1 = allow, 2 = block, 3 = ask.
  bravePrefs = {
    brave = {
      # social media components
      shields = {
        fb_embed_default = false;
        twitter_embed_default = false;
        linkedin_embed_default = false;
      };
      google_login_default = false;
      gcm.channel_status = false; # Google services for push messaging
      de_amp.enabled = true; # auto-redirect AMP pages
      debounce.enabled = true; # auto-redirect tracking URLs
      tracking_query_parameters_filtering_enabled = true;
      reduce_language = true; # language fingerprinting protection
      email_aliases.enabled = false; # Brave email alias service

      # Wallet and Rewards can only be switched off by a managed policy, so hide them
      wallet = {
        default_wallet2 = 1; # Extensions (no fallback)
        default_solana_wallet = 1;
        show_wallet_icon_on_toolbar = false;
      };
      rewards.show_brave_rewards_button_in_location_bar = false;
      new_tab_page.show_rewards = false;
      # On macOS Brave honours this without a managed policy
      brave_vpn = {
        disabled_by_policy = true;
        show_button = false;
      };
    };
    search.suggest_enabled = false;
    credentials_enable_service = false; # password manager
    credentials_enable_autosignin = false;
    autofill.credit_card_enabled = false; # save and fill payment methods
    webrtc.ip_handling_policy = "disable_non_proxied_udp";
    safety_hub.unused_site_permissions_revocation.enabled = true;
    profile = {
      cookie_controls_mode = 1; # block third-party cookies
      default_content_setting_values.javascript_optimizer = 2;
      content_settings.exceptions = {
        # Trackers & ads blocking: Aggressive (what Brave writes when set in brave://settings/shields)
        cosmeticFilteringV2."*,*".setting.cosmeticFilteringV2 = 1;
        shieldsAds."*,*".setting = 2;
        trackers."*,*".setting = 2;
        httpsUpgrades."*,*".setting = 2; # strict
        fingerprintingV2."*,*".setting = 3; # standard
        brave_remember_1p_storage."*,*".setting = 2; # forget me when I close this site
      };
    };
  };
  braveLocalState = {
    background_mode.enabled = false;
    # brave://flags; replaces the whole list, so flags set in the UI are reset on switch.
    # "brave-ai-chat@2" = Disabled: turns off Leo / Ask Leo entirely (the AIChat feature)
    browser.enabled_labs_experiments = [ "brave-ai-chat@2" ];
    brave = {
      p3a.enabled = false;
      stats.reporting_enabled = false; # daily usage ping
    };
    user_experience_metrics.reporting_enabled = false; # diagnostic reports
  };
  braveSeedPrefs = pkgs.writeShellScript "brave-seed-prefs" ''
    set -eu
    dir="/Users/${user}/Library/Application Support/BraveSoftware/Brave-Browser"
    if /usr/bin/pgrep -xq "Brave Browser"; then
      echo "Brave is running, skipping its profile settings (quit it and switch again)" >&2
      exit 0
    fi
    merge() {
      [ -f "$1" ] || return 0
      ${pkgs.jq}/bin/jq --argjson p "$2" '. * $p' "$1" > "$1.tmp"
      chmod 600 "$1.tmp"
      mv "$1.tmp" "$1"
    }
    merge "$dir/Default/Preferences" '${builtins.toJSON bravePrefs}'
    merge "$dir/Local State" '${builtins.toJSON braveLocalState}'
  '';
in
{
  environment.systemPackages = [
    pkgs.alacritty # system-wide so it shows up in /Applications/Nix Apps
    mitos.packages.${pkgs.stdenv.hostPlatform.system}.default
    pkgs.brave
    pkgs.whatsapp-for-mac
  ];

  homebrew.casks = [
    "mac-mouse-fix@2"
    "appcleaner"
    "open-design" # not in nixpkgs
  ];

  # Brave default search engine: Google. The profile copy is signed (Secure Preferences),
  # so it's set as a policy in the user domain, which Jamf leaves alone. Chromium reads
  # non-managed values as "recommended": the default, but a choice in the UI wins.
  system.defaults.CustomUserPreferences."com.brave.Browser" = {
    DefaultSearchProviderEnabled = true;
    DefaultSearchProviderName = "Google";
    DefaultSearchProviderKeyword = "google.com";
    DefaultSearchProviderSearchURL = "https://www.google.com/search?q={searchTerms}";
  };

  system.activationScripts.postActivation.text = ''
    echo "applying Brave settings..."
    /usr/bin/sudo -u ${user} ${braveSeedPrefs}
  '';
}
