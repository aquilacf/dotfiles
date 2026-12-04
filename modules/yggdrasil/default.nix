# Yggdrasil mesh network with yggdrasil-jumper, as system daemons (the TUN device needs root)
{ pkgs, ... }:
let
  sock = "/var/run/yggdrasil.sock";
  stateDir = "/var/lib/yggdrasil";
  listen = [
    # loopback listeners so yggdrasil-jumper can hole-punch client-server protocols
    "tls://127.0.0.1:11814"
    "quic://127.0.0.1:11814"
  ];

  yggdrasilConfig = pkgs.writers.writeJSON "yggdrasil.conf" {
    Peers = [
      "tcp://Yggdrasil.UnderEu.Net:37001"
      "quic://Yggdrasil.UnderEu.Net:37003"
      "tls://ca.us.ygg.informatics.coop:443?key=0000000023fc6ffb62afb79448aefb0943df2e4472cf08bd489f5407378300a2"
    ];
    Listen = listen;
    AdminListen = "unix://${sock}";
    IfName = "auto";
    # The private key is generated once on the machine, never stored in the Nix store
    PrivateKeyPath = "${stateDir}/private.pem";
  };

  yggdrasilStart = pkgs.writeShellScript "yggdrasil-start" ''
    set -eu
    mkdir -p ${stateDir}
    chmod 700 ${stateDir}
    if [ ! -f ${stateDir}/private.pem ]; then
      ${pkgs.yggdrasil}/bin/yggdrasil -genconf | ${pkgs.yggdrasil}/bin/yggdrasil -useconf -exportkey > ${stateDir}/private.pem
      chmod 600 ${stateDir}/private.pem
    fi
    exec ${pkgs.yggdrasil}/bin/yggdrasil -useconffile ${yggdrasilConfig}
  '';

  jumperConfig = pkgs.runCommand "yggdrasil-jumper.toml" { } ''
    cp ${
      (pkgs.formats.toml { }).generate "yggdrasil-jumper-settings" {
        yggdrasil_admin_listen = [ "unix://${sock}" ];
        yggdrasil_listen = listen;
      }
    } $out
    ${pkgs.yggdrasil-jumper}/bin/yggdrasil-jumper --validate --config $out
  '';
in
{
  environment.systemPackages = [
    pkgs.yggdrasil
    pkgs.yggdrasil-jumper
  ];

  launchd.daemons.yggdrasil.serviceConfig = {
    Label = "org.nix-darwin.yggdrasil";
    ProgramArguments = [ "${yggdrasilStart}" ];
    RunAtLoad = true;
    KeepAlive = true;
    StandardOutPath = "/var/log/yggdrasil.log";
    StandardErrorPath = "/var/log/yggdrasil.err.log";
  };

  launchd.daemons.yggdrasil-jumper.serviceConfig = {
    Label = "org.nix-darwin.yggdrasil-jumper";
    ProgramArguments = [
      "/bin/sh"
      "-c"
      # give yggdrasil a moment to create its admin socket
      "sleep 5 && exec ${pkgs.yggdrasil-jumper}/bin/yggdrasil-jumper --loglevel info --reconnect --config ${jumperConfig}"
    ];
    RunAtLoad = true;
    KeepAlive = true;
    StandardOutPath = "/var/log/yggdrasil-jumper.log";
    StandardErrorPath = "/var/log/yggdrasil-jumper.err.log";
  };
}
