# ──────────────────────────────────────────────────────────────
# Staging host: staging.kpbj.fm + stream.staging.kpbj.fm
# ──────────────────────────────────────────────────────────────
{ config, lib, pkgs, ... }:
{
  imports = [
    ./hardware-digitalocean.nix
    ./networking-staging.nix
    ./common.nix
    ./fail2ban.nix
    ./streaming.nix
    ./sync-google-groups.nix
    ./sync-schedule-calendar.nix
    ./token-cleanup.nix
    ./episode-check.nix
    ./listener-snapshots.nix
    ./ga-poller.nix
    ./mailchimp-reconcile.nix
    ./order-cleanup.nix
    ./staged-upload-cleanup.nix
    ./monitoring.nix
    ./nginx.nix
    ./sops.nix
    ./pgbackrest.nix
    ./postgresql.nix
    ./web.nix
  ];

  networking.hostName = "kpbj-staging";

  # ── Intrusion prevention ───────────────────────────────────────
  kpbj.fail2ban.enable = true;

  kpbj.sops.secretsFile = ../secrets/staging-streaming.yaml;

  kpbj.streaming = {
    icecastPort = 8001;
    icecastHostname = "stream.staging.kpbj.fm";
    webhookPort = 9001;
    apiBase = "http://127.0.0.1:4000/api/playout";
    restartOnDeploy = true;
  };

  kpbj.syncGoogleGroups = {
    enable = true;
    dryRun = true;
  };

  # Staging has no calendar of its own. Both hosts read one secrets
  # file, so the dry run compares the staging schedule to the
  # production calendar. The links use the production URL for the
  # same reason.
  kpbj.syncScheduleCalendar = {
    enable = true;
    dryRun = true;
    baseUrl = "https://www.kpbj.fm";
  };

  kpbj.tokenCleanup = {
    enable = true;
    dryRun = false;
  };

  kpbj.episodeCheck = {
    enable = true;
    dryRun = true;
  };

  kpbj.listenerSnapshots = {
    enable = true;
  };

  kpbj.gaPoller = {
    enable = true;
  };

  kpbj.mailchimpReconcile = {
    enable = true;
  };

  kpbj.orderCleanup = {
    enable = true;
    dryRun = false;
  };

  kpbj.stagedUploadCleanup = {
    enable = true;
    dryRun = true;
  };

  kpbj.nginx = {
    domain = "stream.staging.kpbj.fm";
    acmeEmail = "contact@kpbj.fm";
    icecastPort = 8001;
  };

  # ── Monitoring (Grafana + Loki + Alloy) ──────────────────────
  kpbj.monitoring.enable = true;
  kpbj.monitoring.alerting.enable = true;
  kpbj.monitoring.alerting.environment = "staging";

  # ── Secrets for friendly-ghost ──────────────────────────────
  sops.secrets.deepseek_api_key = {
    sopsFile = ../secrets/staging-web.yaml;
  };

  sops.secrets.open_container_api_key = {
    sopsFile = ../secrets/staging-web.yaml;
  };

  sops.secrets.discord_webhook_url = {
    sopsFile = ../secrets/staging-web.yaml;
  };

  sops.templates."grafana.env" = {
    content = ''
      DISCORD_WEBHOOK_URL=${config.sops.placeholder.discord_webhook_url}
    '';
    owner = "grafana";
  };

  systemd.services.grafana.serviceConfig.EnvironmentFile =
    config.sops.templates."grafana.env".path;

  # ── friendly-ghost (LLM log anomaly detection) ──────────────
  # Override DynamicUser so the service can read sops secret files
  # under /run/secrets/ (owned by root). The old watchdog ran as root
  # for the same reason. Other hardening settings are kept.
  systemd.services.friendly-ghost.serviceConfig.DynamicUser = lib.mkForce false;

  services.friendly-ghost = {
    enable = true;
    interval = "*:0/30";

    journal = {
      units = [
        "kpbj-.*"
        "postgresql"
        "sshd"
      ];
      priority = "info";
      ignorePatterns = [
        # ── HTTP noise ──
        "HTTP/[0-9.]+ (200|301|302) "
        # ── Liquidsoap routine ──
        "Ffmpeg_decoder\\.End_of_file"
        "Finished with"
        "Prepared .* (RID|rid)"
        "Could not update timestamps for discarded samples"
        "Header missing"
        "Unsynchronized headers not handled"
        "Incorrect BOM value"
        "Error reading comment frame, skipped"
        "Unsupported MIME type"
        "Unsupported file extension"
        "video: \\{codec: mjpeg"
        "crossfade duration is longer"
        # ── PostgreSQL routine ──
        "automatic (vacuum|analyze) of table"
        "checkpoint (starting|complete)"
        "archived WAL file"
        # ── Bot scanners ──
        "\\.(env|git/config|git/HEAD|wp-admin|wp-login)"
        "androxgh0st"
        "child_process\\.execSync"
        "process\\.mainModule"
        # ── pgBackRest routine ──
        "^P00 +INFO"
        # ── Staging known issues ──
        # sync-google-groups runs with --dry-run in staging against a DB
        # whose User/Host emails have been sanitized to userN@example.com
        # by prod-to-staging.sh. The dry-run diff against the real Google
        # Groups is therefore always large and entirely expected. Drop the
        # structural log lines here; the system prompt explains the rest
        # so bare email addresses don't get misread as an incident.
        "sync-google-groups.*dry.run"
        "WOULD (REMOVE FROM|ADD TO|CHANGE ROLE IN) (STAFF|HOSTS) GROUP"
        "SKIPPED IN (STAFF|HOSTS) GROUP"
        "Computed diff"
        "^={10,}$"
        # sync-schedule-calendar runs with --dry-run in staging. It
        # compares the staging schedule to the production calendar,
        # so each run logs a plan with differences. Drop those lines.
        # Production reports the problems of its calendar, so drop
        # those lines too.
        "sync-schedule-calendar.*dry.run"
        "Computed plan"
        "A person changed one airing in the calendar"
        "Failed to read a calendar event"
      ];
    };

    email = {
      smtpHost = "smtp.gmail.com";
      smtpPort = 587;
      username = "noreply@kpbj.fm";
      from = "noreply@kpbj.fm";
      to = [ "ssbothwell@gmail.com" ];
      subjectPrefix = "[KPBJ STAGING]";
      passwordFile = config.sops.secrets.smtp_password.path;
    };

    llm = {
      enable = true;
      apiUrl = "https://openrouter.ai/api/v1/chat/completions";
      model = "deepseek/deepseek-chat";
      systemPromptFile = pkgs.writeText "friendly-ghost-prompt-staging.txt" (
        builtins.readFile ./scripts/friendly-ghost-prompt.txt
        + ''

          ## Environment Appendix

          This friendly-ghost instance is monitoring the **STAGING** environment.
          Tag every alert with `[STAGING]` in the SUBJECT and with
          `Environment: STAGING` as the first line of the body, as described
          above. Remember that sync-google-groups runs in dry-run here against a
          sanitized DB, so its large diffs are expected.
        ''
      );
      apiKeyFile = config.sops.secrets.open_container_api_key.path;
      maxTokens = 2048;
    };
  };

  # ── pgBackRest (PG backups + WAL archiving) ──────────────────
  # Disabled on staging entirely. No local or S3 backups, no WAL archiving.
  # Staging data is disposable: it's rebuilt from production on demand via
  # `just prod-to-staging`, so there's nothing worth backing up. Production
  # keeps full pgBackRest (repo1 local + repo2 S3).
  kpbj.pgbackrest.enable = false;

  # ── PostgreSQL ───────────────────────────────────────────────
  kpbj.postgresql = {
    enable = true;
    pgPackage = pkgs.postgresql_17;
    dbName = "kpbj_fm";
    dbUser = "kpbj_fm";
    # passwordFile is set by web.nix from SOPS secret
  };

  # ── Web service ──────────────────────────────────────────────
  kpbj.web = {
    enable = true;
    mailchimp.enable = true;
    secretsFile = ../secrets/staging-web.yaml;
    hostname = "staging.kpbj.fm";
    environment = "Staging";
    serverName = "staging.kpbj.fm";
    domain = "staging.kpbj.fm";
    port = 4000;

    # S3 (DigitalOcean Spaces)
    bucketName = "staging-kpbj-storage";
    awsRegion = "sfo3";
    awsEndpointUrl = "https://sfo3.digitaloceanspaces.com";

    # SMTP
    smtpServer = "smtp.gmail.com";
    smtpPort = 587;
    smtpUsername = "noreply@kpbj.fm";
    smtpFromEmail = "noreply@kpbj.fm";
    smtpFromName = "KPBJ 95.9FM";

    # Webhook (co-located on same VPS)
    webhookUrl = "http://127.0.0.1:9001";

    # Stream
    streamUrl = "https://stream.staging.kpbj.fm/";
    metadataUrl = "https://stream.staging.kpbj.fm/status";
  };
}
