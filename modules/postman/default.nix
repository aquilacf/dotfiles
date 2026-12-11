# Postman
{ pkgs, ... }:
{
  environment.systemPackages = [
    (pkgs.postman.overrideAttrs rec {
      version = "12.40.4";
      src = pkgs.fetchurl {
        name = "postman-${version}.zip";
        url = "https://dl.pstmn.io/download/version/${version}/osx_arm64";
        hash = "sha256-8JmsMvCANwmj8ZKaGdeId4RGvEmbiRDtvzqNgfsb0wU=";
      };
    })
  ];
}
