# OpenTofu, also answering to `terraform`
{ config, lib, pkgs, ... }:
let
  cfg = config.dev;
  enabled = cfg.enable && builtins.elem "terraform" cfg.languages;
in
{
  config = lib.mkIf enabled {
    home.packages = [ pkgs.opentofu ] ++ lib.optional cfg.lsp.enable pkgs.tofu-ls;
    home.shellAliases.terraform = "tofu";
  };
}
