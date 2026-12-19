{ lib, stdenvNoCC, fetchurl }:

# Closed-source single binary; latest version at https://tunnelsassetsprod.blob.core.windows.net/cli/cli-version.json
stdenvNoCC.mkDerivation rec {
  pname = "devtunnel";
  version = "1.0.2214+1f0bfebb14";

  src = fetchurl {
    url = "https://tunnelsassetsprod.blob.core.windows.net/cli/${version}/osx-arm64-devtunnel";
    hash = "sha256-DeZLukx7Qg5vPWhz2o14bGDCDzh59iJlJD+XOfoF61M=";
  };

  dontUnpack = true;

  installPhase = ''
    runHook preInstall
    install -Dm755 $src $out/bin/devtunnel
    runHook postInstall
  '';

  meta = {
    description = "Microsoft Dev Tunnels CLI";
    homepage = "https://aka.ms/devtunnels/docs";
    license = lib.licenses.unfree;
    platforms = [ "aarch64-darwin" ];
    mainProgram = "devtunnel";
  };
}
