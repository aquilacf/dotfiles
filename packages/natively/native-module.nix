# Rust napi audio/stealth module (native-module/), built as a plain cdylib
{ lib, rustPlatform, callPackage, apple-sdk_15, jq }:
rustPlatform.buildRustPackage {
  pname = "natively-audio";
  version = "0.1.0";
  src = callPackage ./src.nix { };
  sourceRoot = "source/native-module";
  cargoLock.lockFile = ./native-module.Cargo.lock;
  postPatch = ''
    ln -sf ${./native-module.Cargo.lock} Cargo.lock

    # cidre builds its Objective-C shims with xcodebuild; compile them with clang instead
    cidre="$cargoDepsCopy/cidre-0.11.10"
    chmod -R u+w "$cidre"
    patch -d "$cidre" -p1 < ${./cidre-no-xcode.patch}
    jq '.files = {}' "$cidre/.cargo-checksum.json" > "$cidre/.cargo-checksum.json.new"
    mv "$cidre/.cargo-checksum.json.new" "$cidre/.cargo-checksum.json"
  '';
  nativeBuildInputs = [ jq ];
  buildInputs = [ apple-sdk_15 ];
  doCheck = false;
  installPhase = ''
    runHook preInstall
    mkdir -p $out
    cp target/*/release/libnatively_audio.dylib $out/index.darwin-arm64.node
    install_name_tool -id @loader_path/index.darwin-arm64.node $out/index.darwin-arm64.node
    runHook postInstall
  '';
}
