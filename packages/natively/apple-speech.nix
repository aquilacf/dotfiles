# On-device Apple Speech bridge (native/apple-speech/main.swift), needs the macOS 26+ SDK
{ stdenv, callPackage, swift, apple-sdk_26 }:
stdenv.mkDerivation {
  pname = "natively-apple-speech";
  version = "3.2.1";
  src = callPackage ./src.nix { };

  nativeBuildInputs = [ swift ];
  buildInputs = [ apple-sdk_26 ];
  dontConfigure = true;

  buildPhase = ''
    runHook preBuild
    swiftc -O -parse-as-library -sdk $SDKROOT -target arm64-apple-macosx26.0 \
      native/apple-speech/main.swift -o Natively-asr
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    install -Dm755 Natively-asr $out/Natively-asr
    runHook postInstall
  '';
}
