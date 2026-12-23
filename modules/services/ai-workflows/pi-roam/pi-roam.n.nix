# Pi Roam (https://pi.dev/roam): the Pi agent server, in an Ubuntu container because it has no
# sandbox of its own and its agents run arbitrary commands.
# The whole home is one volume: the install, config, sessions, sign-ins and the agents' projects.
#
# First sign-in: Roam refuses pi.fedeizzo.dev (403) until it is listed in its own settings.
#   ssh -L 8799:127.0.0.1:8799 root@homelab
#   docker exec pi-roam pi-roam        # prints the owner link; open it on the laptop
#   then add pi.fedeizzo.dev under Settings, Public address
# Upgrade (it installs only when missing, so a restart never changes the version):
#   docker exec pi-roam sh -c 'curl -fsSL https://pi.dev/roam/install.sh | sh -s -- --upgrade --yes --no-enroll'
#   systemctl restart docker-pi-roam
{
  flake.modules.nixos.pi-roam = { pkgs, ... }:
    let
      port = 8799;
      stateDir = "/var/lib/pi-roam";
      home = "/home/ubuntu";

      entrypoint = pkgs.writeText "pi-roam-entrypoint.sh" ''
        set -eu
        if [ ! -x "$HOME/.local/bin/pi-roam" ]; then
          curl -fsSL https://pi.dev/roam/install.sh -o /tmp/install.sh
          sh /tmp/install.sh --yes --no-enroll
        fi
        exec pi-roam server --port ${toString port}
      '';
    in
    {
      virtualisation.oci-containers.containers."pi-roam" = {
        # Ubuntu 24.04 with git, curl, python3 and a C toolchain for the agents
        image = "buildpack-deps:noble";
        autoStart = true;
        user = "1000:1000"; # the image's `ubuntu` user
        workdir = home;
        cmd = [ "sh" "/entrypoint.sh" ];
        environment = {
          HOME = home;
          PATH = "${home}/.local/bin:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin";
        };
        volumes = [
          "${stateDir}:${home}"
          "${entrypoint}:/entrypoint.sh:ro"
        ];
        extraOptions = [
          # Roam listens on loopback only, where Traefik reaches it; the agents reach the internal
          # *.fedeizzo.dev services (llama), and also everything listening on homelab's loopback.
          "--network=host"
          "--init"
          "--memory=4g"
          "--cap-drop=ALL"
          "--security-opt=no-new-privileges"
        ];
      };

      fi.services = [
        {
          name = "pi-roam";
          subdomain = "pi";
          host = "127.0.0.1";
          inherit port;
          isExposed = false;
          authType = "none"; # its own sign-in
          dashboardSection = "Tools";
          dashboardIcon = "pi-coding-agent";
          toPersist = [
            {
              directory = stateDir;
              user = "1000";
              group = "1000";
              mode = "u=rwx,g=,o=";
            }
          ];
          toBackup = [ "/persist${stateDir}" ];
        }
      ];
    };
}
