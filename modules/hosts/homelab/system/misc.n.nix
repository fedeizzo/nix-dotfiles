{
  flake.modules.nixos.homelab = { pkgs, ... }: {
    # RTC in local time is never written back by timesyncd, so it drifted to
    # 2025-01-01; the boot-time jump made seerr replay ~2 years of cron jobs
    time.hardwareClockInLocalTime = false;

    # provide a real time-sync.target: reached only once NTP has synced
    systemd.additionalUpstreamSystemUnits = [ "systemd-time-wait-sync.service" ];
    systemd.services.systemd-time-wait-sync.wantedBy = [ "sysinit.target" ];

    nixpkgs.config.permittedInsecurePackages = [
      "aspnetcore-runtime-6.0.36"
      "aspnetcore-runtime-wrapped-6.0.36"
      "dotnet-sdk-6.0.428"
      "dotnet-sdk-wrapped-6.0.428"
    ];

    environment.systemPackages = with pkgs; [
      dnsmasq
      hostapd
    ];

    environment.shellAliases = {
      "update_docker_images" = ''docker images --format "{{.Repository}}:{{.Tag}}" | xargs -L1 docker pull'';
      "restart_docker_containers" = "systemctl restart docker-*.service";
    };

    system.stateVersion = "26.11";
  };
}
