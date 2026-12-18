# Postman
{ pkgs, ... }:
{
  environment.systemPackages = [
    (pkgs.postman.overrideAttrs rec {
      version = "12.41.3";
      src = pkgs.fetchurl {
        name = "postman-${version}.zip";
        url = "https://dl.pstmn.io/download/version/${version}/osx_arm64";
        hash = "sha256-7odhQ1++EBXSJ+s3O1N/7QzK3t5mfmYiqN9+tI8I4jo=";
      };
    })
  ];
}
