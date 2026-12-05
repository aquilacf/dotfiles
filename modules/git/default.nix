# Git (~/.config/git/{config,ignore}) and the GitHub CLI. Personal and business repositories
# sign with the YubiKey; other identities are added by the host.
{ config, pkgs, ... }:
let
  personal = {
    user = {
      email = "hi@aquilafreitas.com";
      signingkey = "CA0901B5B1EDADB3";
    };
    commit.gpgSign = true;
    tag.gpgSign = true;
  };
in
{
  home-manager.users.${config.system.primaryUser} = {
    home.packages = [
      pkgs.gh
      pkgs.commit-lsp
      pkgs.forgelink-cli
    ];

    programs.git = {
      enable = true;
      package = pkgs.git;
      settings = {
        user.name = "Áquila Freitas";
        push = {
          gpgSign = false; # GitHub does not support signed pushes
          autoSetupRemote = true;
        };
        gpg.program = "${pkgs.gnupg}/bin/gpg";
        credential.helper = "osxkeychain";
      };
      ignores = [ "**/.claude/settings.local.json" ];
      includes = [
        {
          condition = "gitdir:~/Projects/Personal/";
          contents = personal;
        }
        {
          condition = "gitdir:~/Projects/Business/";
          contents = personal;
        }
      ];
    };
  };
}
