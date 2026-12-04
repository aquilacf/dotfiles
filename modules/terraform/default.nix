# OpenTofu, also answering to `terraform`
{ config, pkgs, ... }:
{
  home-manager.users.${config.system.primaryUser}.home = {
    packages = [
      pkgs.opentofu
      pkgs.tofu-ls
    ];
    shellAliases.terraform = "tofu";
  };
}
