{ lib, rustPlatform, fetchCrate }:

rustPlatform.buildRustPackage rec {
  pname = "commit-lsp";
  version = "0.2.0";

  src = fetchCrate {
    inherit pname version;
    hash = "sha256-EHZjWOAdBbpg/780wiSvft4UrEBPJEBcP2dI7y7CoJc=";
  };

  # Crates are fetched individually (fetchurl) from the vendored lockfile
  cargoLock.lockFile = ./Cargo.lock;
  postPatch = ''
    cp ${./Cargo.lock} Cargo.lock
  '';

  meta = {
    description = "Language server for commit messages";
    homepage = "https://github.com/texel-sensei/commit-lsp";
    mainProgram = "commit-lsp";
  };
}
