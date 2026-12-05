# Docker through Colima, started at login, with /var/run/docker.sock pointing at its socket,
# and the Dockerfile and Compose language servers.
# The VM size is set per machine in the host's hardware.nix.
{ config, lib, pkgs, ... }:
let
  user = config.system.primaryUser;
  cfg = config.colima;
  hm = config.home-manager.users.${user};
  colimaHome = "${hm.xdg.configHome}/colima";
in
{
  options.colima = {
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

  config = {
    # macOS clears /var/run at boot, so the link is made by a daemon rather than on switch
    launchd.daemons.docker-sock.serviceConfig = {
      Label = "org.nix-darwin.docker-sock";
      ProgramArguments = [
        "/bin/ln"
        "-sf"
        "${hm.home.homeDirectory}/.config/colima/default/docker.sock"
        "/var/run/docker.sock"
      ];
      RunAtLoad = true;
    };

    home-manager.users.${user} = {
      home.packages = with pkgs; [
        colima
        docker-client
        docker-compose
        docker-buildx
        dockerfile-language-server
        compose-language-service
      ];

      home.sessionVariables = {
        COLIMA_HOME = colimaHome;
        COMPOSE_BAKE = "true";
      };

      programs.ssh.includes = [ "~/.config/colima/ssh_config" ];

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
            "aarch64"
            "--runtime"
            "docker"
            "--vm-type"
            "vz"
            "--mount-type"
            "virtiofs"
            "--mount-inotify"
            "--vz-rosetta" # x86_64 images through Rosetta 2
          ];
          RunAtLoad = true;
          KeepAlive = true;
          EnvironmentVariables.PATH = "/etc/profiles/per-user/${user}/bin:/run/current-system/sw/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin";
          EnvironmentVariables.COLIMA_HOME = colimaHome; # launchd has no XDG_CONFIG_HOME, so colima would fall back to ~/.colima
          StandardOutPath = "${hm.home.homeDirectory}/Library/Logs/colima.log";
          StandardErrorPath = "${hm.home.homeDirectory}/Library/Logs/colima.err.log";
        };
      };
    };
  };
}
