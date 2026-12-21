# ──────────────────────────────────────────────────────────────
# Nginx reverse proxy + ACME (Let's Encrypt)
# ──────────────────────────────────────────────────────────────
#
# HTTP-01 challenge works because the stream DNS records are
# Cloudflare DNS-only (not proxied).
# ──────────────────────────────────────────────────────────────
{ config, lib, ... }:

let
  cfg = config.kpbj.nginx;
in
{
  options.kpbj.nginx = {
    domain = lib.mkOption {
      type = lib.types.str;
      description = "Domain for the streaming server (e.g. stream.kpbj.fm).";
    };

    acmeEmail = lib.mkOption {
      type = lib.types.str;
      description = "Email for Let's Encrypt ACME registration.";
    };

    icecastPort = lib.mkOption {
      type = lib.types.port;
      description = "Local port where Icecast is listening.";
    };

    enableSSL = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Enable ACME certificates and force HTTPS for the streaming vhost.";
    };
  };

  config = {
    # ── ACME ──────────────────────────────────────────────────
    security.acme = {
      acceptTerms = true;
      defaults.email = cfg.acmeEmail;
    };

    # ── Nginx ─────────────────────────────────────────────────
    services.nginx = {
      enable = true;
      recommendedTlsSettings = true;
      recommendedProxySettings = true;

      # Limit the open stream connections of each client IP. Safari can
      # open a new connection to the stream each minute and keep the old
      # ones open, until the client cap of Icecast is full. The stream
      # DNS records are DNS-only, so $binary_remote_addr is the real IP.
      appendHttpConfig = ''
        limit_conn_zone $binary_remote_addr zone=stream_per_ip:1m;
      '';

      virtualHosts.${cfg.domain} = {
        forceSSL = cfg.enableSSL;
        enableACME = cfg.enableSSL;

        locations."= /" = {
          proxyPass = "http://127.0.0.1:${toString cfg.icecastPort}/stream";
          extraConfig = ''
            limit_conn stream_per_ip 5;
            proxy_buffering off;
            proxy_read_timeout 24h;
            proxy_send_timeout 24h;
          '';
        };

        locations."= /status" = {
          proxyPass = "http://127.0.0.1:${toString cfg.icecastPort}/status-json.xsl";
        };

        locations."/" = {
          proxyPass = "http://127.0.0.1:${toString cfg.icecastPort}";
          extraConfig = ''
            limit_conn stream_per_ip 5;
            proxy_buffering off;
            proxy_read_timeout 24h;
            proxy_send_timeout 24h;
          '';
        };
      };
    };

    # Nginx needs access to ACME certs
    users.users.nginx.extraGroups = [ "acme" ];

    # Avoid a deploy-time race where nixos-rebuild restarts nginx
    # concurrently with acme-renew rewriting cert/key files; nginx can
    # observe a half-written pair and fail with "key values mismatch".
    # A 10s back-off across 5 retries gives acme units time to finish
    # their atomic rename before nginx's next attempt.
    systemd.services.nginx.serviceConfig = {
      RestartSec = "10s";
      StartLimitBurst = 5;
      StartLimitIntervalSec = 60;
    };
  };
}
