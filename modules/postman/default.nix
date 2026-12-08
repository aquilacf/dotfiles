# Postman
{ pkgs, ... }:
{
  environment.systemPackages = [
    (pkgs.postman.overrideAttrs rec {
      version = "12.40.1";
      src = pkgs.fetchurl {
        name = "postman-${version}.zip";
        url = "https://dl.pstmn.io/download/version/${version}/osx_arm64";
        hash = "sha256-rK4pk+V/0U0T7Qp/177UIwF7qx+ztCW4CnOlfODepf8=";
      };
    })
  ];
}
