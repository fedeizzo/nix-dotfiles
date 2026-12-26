{
  flake.modules.nixos.crosspoint-sync = { config, lib, pkgs, ... }:
    let
      port = 8091;
      stateDir = "/var/lib/crosspoint-sync";
      uid = 940;
    in
    {
      # KOReader-compatible sync server for CrossPoint and KOReader e-readers
      virtualisation.oci-containers.containers.crosspoint-sync = {
        image = "ghcr.io/crosspoint-reader/crosspoint-sync:main";
        autoStart = true;
        user = "${toString uid}:${toString uid}";
        # Loopback only: TRUST_PROXY requires that every request comes through Traefik
        ports = [ "127.0.0.1:${toString port}:8080" ];
        volumes = [ "${stateDir}:/data" ];
        # calibre.fedeizzo.dev is tailnet only, which the container can't reach: add the OPDS catalog
        # as http://calibre.internal:<calibre-web port>/opds
        extraOptions = [ "--add-host=calibre.internal:host-gateway" ];
        environmentFiles = [ config.sops.templates."crosspoint-sync.env".path ];
        environment = {
          TRUST_PROXY = "true";
          # The service is on the internet: set to "false" only while adding an account
          REGISTRATION_DISABLED = "true";
        };
      };

      # impermanence sets the owner only when it creates the directory; keep the data readable to
      # the container user if the uid changes
      systemd.services.docker-crosspoint-sync.serviceConfig.ExecStartPre = lib.mkBefore [
        "${lib.getExe' pkgs.coreutils "chown"} -R ${toString uid}:${toString uid} ${stateDir}"
      ];

      networking.firewall.interfaces.docker0.allowedTCPPorts = [ config.services.calibre-web.listen.port ];

      # Encrypts the logins of linked services: changing it makes the saved ones unreadable
      sops.secrets.crosspoint-sync-token-enc-key = {
        sopsFile = ./crosspoint-sync-homelab-secrets.yaml;
        key = "token-enc-key";
      };
      sops.templates."crosspoint-sync.env" = {
        content = "TOKEN_ENC_KEY=${config.sops.placeholder.crosspoint-sync-token-enc-key}";
        restartUnits = [ "docker-crosspoint-sync.service" ];
      };

      users.users.crosspoint = {
        inherit uid;
        isSystemUser = true;
        group = "crosspoint";
      };
      users.groups.crosspoint.gid = uid;

      fi.services = [
        {
          name = "crosspoint-sync";
          subdomain = "crosspoint";
          inherit port;
          dashboardSection = "Media";
          # E-readers can't join the tailnet or follow an Authentik redirect
          isExposed = true;
          toPersist = [
            {
              directory = stateDir;
              user = "crosspoint";
              group = "crosspoint";
              mode = "u=rwx,g=,o=";
            }
          ];
          toBackup = [ "/persist${stateDir}" ];
        }
      ];
    };
}
