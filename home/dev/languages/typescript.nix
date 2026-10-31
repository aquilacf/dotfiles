{ config, lib, pkgs, ... }:
let
  cfg = config.dev;
  enabled = cfg.enable && builtins.elem "typescript" cfg.languages;
in
{
  config = lib.mkIf enabled {
    home.packages = [ pkgs.typescript ];
  };
}
