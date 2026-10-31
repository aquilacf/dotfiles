{ config, lib, pkgs, ... }:
let
  cfg = config.dev;
  enabled = cfg.enable && builtins.elem "dotnet" cfg.languages;
  dotnet = pkgs.dotnetCorePackages.combinePackages (
    map (v: pkgs.dotnetCorePackages."sdk_${v}") cfg.dotnet.sdks
  );
in
{
  options.dev.dotnet.sdks = lib.mkOption {
    type = lib.types.listOf lib.types.str;
    default = [
      "8_0"
      "10_0"
    ];
    example = [ "10_0" ];
    description = "SDKs to combine, as nixpkgs `dotnetCorePackages.sdk_<version>` suffixes";
  };

  config = lib.mkIf enabled {
    home.packages = [ dotnet ] ++ lib.optional cfg.lsp.enable pkgs.roslyn-ls;
    home.sessionVariables = {
      DOTNET_ROOT = "${dotnet}/share/dotnet";
      DOTNET_CLI_TELEMETRY_OPTOUT = "true";
    };
    home.sessionPath = [ "$HOME/.dotnet/tools" ];
  };
}
