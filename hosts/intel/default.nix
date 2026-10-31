# Personal Intel Mac, on the 26.05 release. Set `user` to the macOS user name (`whoami`)
# before the first switch.
{ ... }:
let
  user = "aquila";
in
{
  system.primaryUser = user;

  home-manager.users.${user} = {
    dev = {
      enable = true;
      languages = [
        "dotnet"
        "rust"
      ];
      lsp.enable = true;
      docker.enable = true;
    };
    personalTools.enable = true;
  };
}
