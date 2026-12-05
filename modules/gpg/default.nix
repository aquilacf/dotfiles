# GnuPG with the YubiKey: gpg.conf, scdaemon.conf, public key and trust are declarative. The
# agent also serves SSH (modules/ssh opts hosts in with IdentityAgent $GPG_SSH_AUTH_SOCK).
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser} =
    { config, ... }:
    {
      programs.gpg = {
        enable = true;
        # The activation script imports the public key with this exact gpg; with null it
        # would look up "gpg" on a PATH that doesn't include system packages
        package = pkgs.gnupg;
        homedir = "${config.home.homeDirectory}/.config/gnupg"; # also exports GNUPGHOME

        # Home Manager's defaults already cover the cipher/digest preferences from
        # https://github.com/drduh/YubiKey-Guide/blob/master/config/gpg.conf
        settings = {
          charset = "utf-8";
          no-greeting = true;
          armor = true;
          throw-keyids = true; # breaks Mailvelope, hides recipient key IDs
          require-secmem = true;
        };

        scdaemonSettings.disable-ccid = true;

        publicKeys = [
          {
            source = ../../assets/yubikey.gpg;
            trust = "ultimate";
          }
        ];
      };

      home.packages = [ pkgs.pinentry_mac ];
      home.sessionVariables.GPG_KEYID = "0xCA0901B5B1EDADB3";

      # The agent starts on demand and at login, like the old setup. Home Manager's
      # services.gpg-agent launchd module is socket-activated in a system directory, which
      # can't be verified without the YubiKey, so only its config files are declared.
      xdg.configFile."gnupg/gpg-agent.conf".text = ''
        enable-ssh-support
        default-cache-ttl 60
        max-cache-ttl 120
        pinentry-program ${pkgs.pinentry_mac}/Applications/pinentry-mac.app/Contents/MacOS/pinentry-mac
      '';

      # Keygrips of the keys exposed over ssh (the YubiKey authentication subkey)
      xdg.configFile."gnupg/sshcontrol".text = ''
        F7ABCF3E7B38E761F7DA7852D995E907EBAD43D0
      '';

      programs.zsh = {
        profileExtra = ''
          ${pkgs.gnupg}/bin/gpgconf --launch gpg-agent
        '';
        initContent = ''
          export GPG_TTY=$(tty)
          # Only ssh hosts that opt in (IdentityAgent $GPG_SSH_AUTH_SOCK) use the YubiKey agent
          export GPG_SSH_AUTH_SOCK="$(${pkgs.gnupg}/bin/gpgconf --list-dirs agent-ssh-socket)"
        '';
      };
    };
}
