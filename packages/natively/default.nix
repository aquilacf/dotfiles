# Built from source without the private `premium` submodule: the source-available build runs without it.
# Skipped vs the release: bundled model downloads, auto-update.
{ lib, buildNpmPackage, callPackage, nodejs_22, electron_43, python3, makeWrapper }:
let
  electron = electron_43;
  native = callPackage ./native-module.nix { };
  appleSpeech = callPackage ./apple-speech.nix { };
in
buildNpmPackage {
  pname = "natively";
  version = "3.2.1";
  src = callPackage ./src.nix { };

  nodejs = nodejs_22;
  npmDepsHash = "sha256-6jolIFTRXM73K36AUa8nrvhZjBkws5iZ316SR00U8Mo=";
  npmFlags = [ "--ignore-scripts" ];
  makeCacheWritable = true;
  dontNpmBuild = true;
  env.ELECTRON_SKIP_BINARY_DOWNLOAD = "1";

  nativeBuildInputs = [ python3 ];

  buildPhase = ''
    runHook preBuild
    npm run build
    NATIVELY_CORE_SMOKE=1 node scripts/build-electron.js # premium imports stay unresolved (the repo's own mode for builds without the private submodule)

    # keytar's node-addon-api puts -1 in an enum constant, which clang now rejects; keytar never uses typed arrays
    find node_modules -path '*node-addon-api/napi.h' -exec sed -i 's/static_cast<napi_typedarray_type>(-1)/napi_int8_array/' {} +

    # better-sqlite3 and keytar must match Electron's ABI
    npm rebuild better-sqlite3 keytar --ignore-scripts=false --build-from-source --nodedir=${electron.headers}
    npm prune --omit=dev --offline
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall
    app=$out/Applications/Natively.app
    mkdir -p $out/Applications
    cp -R ${electron}/Applications/Electron.app $app
    chmod -R u+w $app
    res=$app/Contents/Resources/app
    mkdir -p $res/native-module
    cp -R dist dist-electron node_modules package.json $res/
    cp native-module/index.js native-module/index.d.ts native-module/package.json $res/native-module/
    cp ${native}/index.darwin-arm64.node $res/native-module/
    install -Dm755 ${appleSpeech}/Natively-asr $res/resources/apple-speech/Natively-asr
    runHook postInstall
  '';

  dontFixup = true;

  meta = {
    description = "AI meeting assistant, interview copilot and note taker";
    homepage = "https://github.com/Natively-AI-assistant/natively-cluely-ai-assistant";
    platforms = [ "aarch64-darwin" ];
    mainProgram = "Natively";
  };
}
