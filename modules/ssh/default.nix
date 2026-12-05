# SSH: ~/.ssh/config. GitHub is reached through the git.aquilafreitas.com alias, which
# authenticates with the YubiKey over the GPG agent.
{ config, ... }:
{
  home-manager.users.${config.system.primaryUser} = {
    programs.ssh = {
      enable = true;
      enableDefaultConfig = false;
      settings = {
        "*" = {
          AddKeysToAgent = "yes";
          UseKeychain = "yes";
        };
        "git.aquilafreitas.com" = {
          HostName = "github.com";
          IdentitiesOnly = "yes";
          IdentityFile = "~/.ssh/yubikey.pub";
          IdentityAgent = "$GPG_SSH_AUTH_SOCK";
        };
      };
    };

    home.file.".ssh/yubikey.pub".source = ../../assets/yubikey.pub;
  };
}
