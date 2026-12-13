# .NET SDKs and the Roslyn language server
{ config, lib, pkgs, ... }:
let
  dotnet = pkgs.dotnetCorePackages.combinePackages (
    map (v: pkgs.dotnetCorePackages."sdk_${v}") config.dotnet.sdks
  );
in
{
  options.dotnet.sdks = lib.mkOption {
    type = lib.types.listOf lib.types.str;
    default = [
      "10_0"
      "11_0"
    ];
    example = [ "10_0" ];
    description = "SDKs to combine, as nixpkgs `dotnetCorePackages.sdk_<version>` suffixes";
  };

  config.home-manager.users.${config.system.primaryUser}.home = {
    packages = [
      dotnet
      pkgs.roslyn-ls
    ];
    sessionVariables = {
      DOTNET_ROOT = "${dotnet}/share/dotnet";
      DOTNET_CLI_TELEMETRY_OPTOUT = "true";
    };
    sessionPath = [ "$HOME/.dotnet/tools" ];
  };
}
