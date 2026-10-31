# Docker through Colima, started at login
{ config, lib, pkgs, ... }:
let
  cfg = config.dev.docker;
  home = config.home.homeDirectory;
  appleSilicon = pkgs.stdenv.hostPlatform.isAarch64;
in
{
  options.dev.docker = {
    enable = lib.mkEnableOption "Docker CLI, Compose, Buildx and a Colima VM that starts at login";
    cpus = lib.mkOption {
      type = lib.types.int;
      default = 2;
    };
    memory = lib.mkOption {
      type = lib.types.int;
      default = 4;
      description = "GiB";
    };
    disk = lib.mkOption {
      type = lib.types.int;
      default = 32;
      description = "GiB";
    };
  };

  config = lib.mkIf (cfg.enable && pkgs.stdenv.isDarwin) {
    home.packages = with pkgs; [
      colima
      docker-client
      docker-compose
      docker-buildx
    ];

    home.sessionVariables = {
      DOCKER_HOST = "unix://${home}/.colima/default/docker.sock";
      COMPOSE_BAKE = "true";
    };

    programs.ssh.includes = [ "~/.colima/ssh_config" ];

    launchd.agents.colima = {
      enable = true;
      config = {
        ProgramArguments = [
          "${pkgs.colima}/bin/colima"
          "start"
          "--foreground"
          # Colima rewrites colima.yaml on start, so the VM settings are flags, not a store file
          "--cpus"
          (toString cfg.cpus)
          "--memory"
          (toString cfg.memory)
          "--disk"
          (toString cfg.disk)
          "--arch"
          (if appleSilicon then "aarch64" else "x86_64")
          "--runtime"
          "docker"
          "--vm-type"
          "vz"
          "--mount-type"
          "virtiofs"
          "--mount-inotify"
        ]
        ++ lib.optional appleSilicon "--vz-rosetta"; # x86_64 images through Rosetta 2
        RunAtLoad = true;
        KeepAlive = true;
        EnvironmentVariables.PATH = "/etc/profiles/per-user/${config.home.username}/bin:/run/current-system/sw/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin";
        StandardOutPath = "${home}/Library/Logs/colima.log";
        StandardErrorPath = "${home}/Library/Logs/colima.err.log";
      };
    };
  };
}
