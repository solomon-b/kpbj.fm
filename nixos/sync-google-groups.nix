# ──────────────────────────────────────────────────────────────
# Google Groups sync job: hourly systemd timer
# ──────────────────────────────────────────────────────────────
#
# Runs the sync-google-groups CLI as a oneshot systemd service on a
# timer. Reads Google service account credentials from SOPS
# secrets. Staging runs in --dry-run mode.
# ──────────────────────────────────────────────────────────────
{ config, lib, pkgs, sync-google-groups, ... }:

let
  cfg = config.kpbj.syncGoogleGroups;
in
{
  options.kpbj.syncGoogleGroups = {
    enable = lib.mkEnableOption "KPBJ Google Groups sync job";

    dryRun = lib.mkOption {
      type = lib.types.bool;
      default = false;
      description = "Run in dry-run mode (no side effects).";
    };

    timerInterval = lib.mkOption {
      type = lib.types.str;
      default = "hourly";
      description = "Systemd calendar spec for how often to run the job.";
    };
  };

  config = lib.mkIf cfg.enable {
    # ── SOPS secrets ────────────────────────────────────────────
    sops.secrets.google_sa_email = {
      sopsFile = ../secrets/google.yaml;
      restartUnits = [ "kpbj-sync-google-groups.service" ];
    };
    sops.secrets.google_sa_private_key = {
      sopsFile = ../secrets/google.yaml;
      restartUnits = [ "kpbj-sync-google-groups.service" ];
    };
    sops.secrets.google_delegated_user = {
      sopsFile = ../secrets/google.yaml;
      restartUnits = [ "kpbj-sync-google-groups.service" ];
    };
    # The email of the Hosts group. The name is older than the Staff group.
    sops.secrets.google_group_email = {
      sopsFile = ../secrets/google.yaml;
      restartUnits = [ "kpbj-sync-google-groups.service" ];
    };
    sops.secrets.google_staff_group_email = {
      sopsFile = ../secrets/google.yaml;
      restartUnits = [ "kpbj-sync-google-groups.service" ];
    };

    # ── Systemd service ─────────────────────────────────────────
    systemd.services.kpbj-sync-google-groups = {
      description = "KPBJ Google Groups sync";

      # Wait for postgresql to be available
      after = [ "postgresql.service" ];
      requires = [ "postgresql.service" ];

      serviceConfig = {
        Type = "oneshot";
        DynamicUser = true;
        RuntimeDirectory = "kpbj-sync-google-groups";
        RuntimeDirectoryMode = "0700";

        # Reuse the existing kpbj-web.env which contains DATABASE_URL
        EnvironmentFile = [ config.sops.templates."kpbj-web.env".path ];

        # The '+' prefix runs ExecStartPre as root so it can read
        # sops secret files, then copies them to RuntimeDirectory
        # where the DynamicUser can read them.
        ExecStartPre = "+" + pkgs.writeShellScript "kpbj-sync-google-groups-setup" ''
          set -euo pipefail
          dir=/run/kpbj-sync-google-groups
          cp ${config.sops.secrets.google_sa_email.path} "$dir/sa-email"
          cp ${config.sops.secrets.google_sa_private_key.path} "$dir/sa-private-key"
          cp ${config.sops.secrets.google_delegated_user.path} "$dir/delegated-user"
          cp ${config.sops.secrets.google_group_email.path} "$dir/hosts-group-email"
          cp ${config.sops.secrets.google_staff_group_email.path} "$dir/staff-group-email"

          # Chown to the DynamicUser so ExecStart can read the secrets.
          # The RuntimeDirectory (0700) already restricts access.
          chown "$(stat -c %u "$dir")" "$dir"/*
        '';

        ExecStart = pkgs.writeShellScript "kpbj-sync-google-groups-run" ''
          set -euo pipefail
          dir=/run/kpbj-sync-google-groups
          exec ${sync-google-groups}/bin/sync-google-groups \
            --sa-email "$(cat "$dir/sa-email")" \
            --sa-private-key "$(cat "$dir/sa-private-key")" \
            --delegated-user "$(cat "$dir/delegated-user")" \
            --hosts-group-email "$(cat "$dir/hosts-group-email")" \
            --staff-group-email "$(cat "$dir/staff-group-email")" \
            ${lib.optionalString cfg.dryRun "--dry-run"}
        '';

        # Hardening
        NoNewPrivileges = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        PrivateTmp = true;
      };
    };

    # ── Systemd timer ───────────────────────────────────────────
    systemd.timers.kpbj-sync-google-groups = {
      description = "Run KPBJ Google Groups sync on a schedule";
      wantedBy = [ "timers.target" ];

      timerConfig = {
        OnCalendar = cfg.timerInterval;
        Persistent = true;
      };
    };
  };
}
