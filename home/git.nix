# Git: ~/.config/git/{config,ignore}. Personal and business repositories sign with the YubiKey;
# the work identity comes from work-nix (hosts/default).
{ pkgs, ... }:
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
}
