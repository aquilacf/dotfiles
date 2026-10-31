# Developer tooling, chosen per machine: languages, their language servers and Docker.
# Kept in step with modules/home/dev in the work repo (only the option prefix differs).
{ config, lib, pkgs, ... }:
let
  cfg = config.dev;
  all = [
    "dotnet"
    "rust"
    "typescript"
    "terraform"
    "sql"
  ];
in
{
  imports = [
    ./lsp.nix
    ./docker.nix
    ./languages/dotnet.nix
    ./languages/rust.nix
    ./languages/typescript.nix
    ./languages/terraform.nix
    ./languages/sql.nix
  ];

  options.dev = {
    enable = lib.mkEnableOption "the developer baseline (gh) and the languages below";
    languages = lib.mkOption {
      type = lib.types.listOf (lib.types.enum all);
      default = [ ];
      example = [ "dotnet" ];
      description = "Toolchains to install";
    };
    extraPackages = lib.mkOption {
      type = lib.types.listOf lib.types.package;
      default = [ ];
      description = "Additional tools for this machine";
    };
  };

  config = lib.mkIf cfg.enable {
    home.packages = [ pkgs.gh ] ++ cfg.extraPackages;
  };
}
