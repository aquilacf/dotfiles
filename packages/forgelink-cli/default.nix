{ lib, rustPlatform, fetchCrate }:

rustPlatform.buildRustPackage rec {
  pname = "forgelink-cli";
  version = "0.3.12";

  src = fetchCrate {
    inherit pname version;
    hash = "sha256-zajLt4NBfdzMJAFHCHVcbwm6z5hvjsFbIeyrMrgoDp0=";
  };

  # Crates are fetched individually (fetchurl) from the vendored lockfile
  cargoLock.lockFile = ./Cargo.lock;
  postPatch = ''
    cp ${./Cargo.lock} Cargo.lock
  '';

  meta = {
    description = "CLI for generating shareable URLs to files in hosted git repositories";
    homepage = "https://github.com/dpassen/forgelink";
    mainProgram = "forgelink";
  };
}
