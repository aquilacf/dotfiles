{ lib, buildNpmPackage, importNpmLock, fetchurl }:

# Prebuilt npm tarball + a lockfile generated from it (upstream ships none).
# Install scripts are skipped: sqlite3 and esbuild would download binaries, and sqlite3 is
# only loaded when connecting to a SQLite database.
let
  packageLock = lib.importJSON ./package-lock.json;
in
buildNpmPackage rec {
  pname = "sql-language-server";
  version = "1.7.1";

  src = fetchurl {
    url = "https://registry.npmjs.org/sql-language-server/-/sql-language-server-${version}.tgz";
    hash = "sha256-yS/orodW+GvIk+w9/22FZT3iQutnGvBDCAcGTbednNY=";
  };

  postPatch = ''
    cp ${./package-lock.json} package-lock.json
  '';

  npmDeps = importNpmLock {
    package = packageLock.packages."";
    inherit packageLock;
  };
  npmConfigHook = importNpmLock.npmConfigHook;
  npmFlags = [ "--ignore-scripts" ];
  dontNpmBuild = true;

  meta = {
    description = "SQL language server";
    homepage = "https://github.com/joe-re/sql-language-server";
    license = lib.licenses.mit;
    mainProgram = "sql-language-server";
  };
}
