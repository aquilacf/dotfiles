{
  nixpkgs.hostPlatform = "aarch64-darwin";

  colima = {
    cpus = 2;
    memory = 4;
    disk = 32;
  };
}
