{ lib, buildNpmPackage, importNpmLock, fetchurl }:

# Prebuilt npm tarball + a lockfile generated from it (upstream ships none).
# importNpmLock fetches each dependency individually from the lockfile.
let
  packageLock = lib.importJSON ./package-lock.json;
in
buildNpmPackage rec {
  pname = "compose-language-service";
  version = "1.0.0";

  src = fetchurl {
    url = "https://registry.npmjs.org/@microsoft/compose-language-service/-/compose-language-service-${version}.tgz";
    hash = "sha256-oFxyQVqU2568v1H5nsoIL5PZnh54rkvT0YftpoMsnV8=";
  };

  postPatch = ''
    cp ${./package-lock.json} package-lock.json
  '';

  npmDeps = importNpmLock {
    package = packageLock.packages."";
    inherit packageLock;
  };
  npmConfigHook = importNpmLock.npmConfigHook;
  dontNpmBuild = true;

  meta = {
    description = "Language service for Docker Compose files";
    homepage = "https://github.com/microsoft/vscode-containers";
    license = lib.licenses.mit;
    mainProgram = "docker-compose-langserver";
  };
}
