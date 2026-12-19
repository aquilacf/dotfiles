# .NET SDKs, the Roslyn language server, the Aspire CLI and the Dev Tunnels CLI (packages/devtunnel)
{ config, lib, pkgs, aspire, ... }:
let
  dotnet = pkgs.dotnetCorePackages.combinePackages (
    map (v: pkgs.dotnetCorePackages."sdk_${v}") config.dotnet.sdks
  );
  aspireCli = aspire.packages.${pkgs.stdenv.hostPlatform.system}.aspire-cli;
  aspireCompletions = pkgs.runCommand "aspire-zsh-completions" { } ''
    export HOME=$TMPDIR DOTNET_CLI_TELEMETRY_OPTOUT=true ASPIRE_CLI_TELEMETRY_OPTOUT=true
    mkdir -p $out/share/zsh/site-functions
    ${aspireCli}/bin/aspire completions script zsh --nologo --non-interactive > $out/share/zsh/site-functions/_aspire
  '';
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
      aspireCli
      aspireCompletions
      pkgs.devtunnel
    ];
    sessionVariables = {
      DOTNET_ROOT = "${dotnet}/share/dotnet";
      DOTNET_CLI_TELEMETRY_OPTOUT = "true";
    };
    sessionPath = [ "$HOME/.dotnet/tools" ];
  };
}
