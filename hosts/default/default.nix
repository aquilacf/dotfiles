# Work MacBook (Apple Silicon): personal setup plus the work modules it needs
{ inputs, ... }:
let
  user = "aquila.Freitas";
in
{
  imports = [ inputs.work-nix.darwinModules.apps ];

  system.primaryUser = user;
  work.apps.enable = true;

  home-manager.users.${user} = {
    imports = with inputs.work-nix.homeModules; [
      aws
      claude
      certs
      git
      aliases
    ];

    work = {
      aws.enable = true;
      claude.enable = true;
      certs.enable = true;
      git.enable = false; # only the work identity; the base git config is personal
      aliases.enable = true;
    };

    dev = {
      enable = true;
      languages = [
        "dotnet"
        "rust"
        "typescript"
        "terraform"
        "sql"
      ];
      lsp.enable = true;
      docker.enable = true;
    };
    personalTools.enable = true;
    litellm.enable = true;
  };
}
