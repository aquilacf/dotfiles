{ buildGo126Module, fetchFromGitHub }:

# Go 1.27 drops the http2 server that the vendored grpc needs
buildGo126Module rec {
  pname = "anyquery";
  version = "0.5.1";

  src = fetchFromGitHub {
    owner = "julien040";
    repo = "anyquery";
    tag = version;
    hash = "sha256-ktDL9GjDs8V/47Bp/cZaa3TGX0yZv1CnFYE9V50n5AQ=";
  };

  vendorHash = "sha256-CQaxLANz+fqbw7Y4q5LL3ELULqqqzluTeAjOBiwRM6Q=";

  subPackages = [ "." ];
  tags = [ "vtable" "fts5" "sqlite_json" "sqlite_math_functions" "prql" ];
  ldflags = [ "-s" "-w" "-X main.version=${version}" ];
  doCheck = false;

  meta = {
    description = "Query anything (apps, files, APIs) with SQL";
    homepage = "https://github.com/julien040/anyquery";
    mainProgram = "anyquery";
  };
}
