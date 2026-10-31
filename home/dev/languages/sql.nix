{ config, lib, pkgs, ... }:
let
  cfg = config.dev;
  enabled = cfg.enable && builtins.elem "sql" cfg.languages;
in
{
  config = lib.mkIf enabled {
    home.packages = [ pkgs.sql-formatter ] ++ lib.optional cfg.lsp.enable pkgs.sql-language-server;
  };
}
