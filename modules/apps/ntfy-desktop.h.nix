# Shows the server alerts sent to ntfy (Gatus, Grafana) as desktop notifications.
# Remembers the last message, so alerts sent while the laptop slept or was offline appear once
# it is back. Uses the HTTP stream: `ntfy subscribe` doesn't catch up after a lost connection.
{
  flake.modules.homeManager.ntfy-desktop = { pkgs, lib, ... }:
    let
      url = "https://ntfy.fedeizzo.dev/alerts/json";

      ntfy-desktop = pkgs.writeShellApplication {
        name = "ntfy-desktop";
        runtimeInputs = with pkgs; [ coreutils curl jq libnotify ];
        text = ''
          last="$STATE_DIRECTORY/last-id"
          # First run: only new messages.
          [ -s "$last" ] || date +%s > "$last"

          # ntfy sends a keepalive every 45 s. Two silent minutes mean a dead connection, as after
          # a suspend: curl stops and systemd starts the service again.
          curl --silent --show-error --fail --no-buffer --connect-timeout 10 \
            --speed-limit 1 --speed-time 120 "${url}?since=$(cat "$last")" |
            while IFS= read -r line; do
              [ "$(jq -r .event <<< "$line")" = message ] || continue
              title=$(jq -r '.title // .topic' <<< "$line")
              # The notification body accepts markup.
              body=$(jq -r '.message // "" | @html' <<< "$line")
              urgency=$(jq -r 'if (.priority // 3) >= 4 then "critical" else "normal" end' <<< "$line")
              notify-send --app-name=ntfy --urgency="$urgency" -- "$title" "$body"
              jq -r .id <<< "$line" > "$last"
            done
        '';
      };
    in
    {
      systemd.user.services.ntfy-desktop = {
        Unit = {
          Description = "Desktop notifications for ntfy alerts";
          PartOf = [ "graphical-session.target" ];
          After = [ "graphical-session.target" ];
          StartLimitIntervalSec = 0; # keep trying while offline
        };
        Service = {
          ExecStart = lib.getExe ntfy-desktop;
          StateDirectory = "ntfy-desktop";
          Restart = "always";
          RestartSec = 15;
        };
        Install.WantedBy = [ "graphical-session.target" ];
      };
    };
}
