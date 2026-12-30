{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.services.siphon;
  inherit (lib) mkOption types;

  # Strict enough that it needs no escaping in Dhall.
  baseUrl = types.strMatching "https?://[^\"\\$[:space:]]+";

  # Not lib.generators.toDhall: it writes 9999 as an Integer, siphon wants a Natural.
  settings = pkgs.writeText "siphon.dhall" ''
    { databasePath = "/var/lib/siphon/siphon.db"
    , port = ${toString cfg.port}
    , tokenUrl = "${cfg.tokenUrl}"
    , listingUrl = "${cfg.listingUrl}"
    }
  '';

  hardening = {
    DynamicUser = true;
    UMask = "0077";
    CapabilityBoundingSet = "";
    LockPersonality = true;
    MemoryDenyWriteExecute = true;
    PrivateDevices = true;
    PrivateUsers = true;
    ProcSubset = "pid";
    ProtectClock = true;
    ProtectControlGroups = true;
    ProtectHome = true;
    ProtectHostname = true;
    ProtectKernelLogs = true;
    ProtectKernelModules = true;
    ProtectKernelTunables = true;
    ProtectProc = "invisible";
    RestrictAddressFamilies = [
      "AF_INET"
      "AF_INET6"
      # NixOS resolves names through nscd's socket.
      "AF_UNIX"
    ];
    RestrictNamespaces = true;
    RestrictRealtime = true;
    SystemCallArchitectures = "native";
    SystemCallErrorNumber = "EPERM";
    SystemCallFilter = [
      "@system-service"
      "~@privileged @resources"
    ];
  };
in
{
  options.services.siphon = {
    enable = lib.mkEnableOption "Siphon, which serves the good posts of subreddits as RSS";

    package = mkOption {
      type = types.package;
      defaultText = lib.literalMD "the package of Siphon's flake";
      description = "The package with the executable `siphon`.";
    };

    port = mkOption {
      type = types.port;
      default = 9999;
      description = "The port on 127.0.0.1.";
    };

    environmentFile = mkOption {
      # Rejects ./secret.env, which would end up in the world-readable store.
      type = types.externalPath;
      example = "/run/agenix/siphon.env";
      description = ''
        A file with Reddit's login: `REDDIT_CLIENT_ID`, `REDDIT_CLIENT_SECRET` and `REDDIT_USER`, one `NAME=value` per
        line. systemd reads it as root, see `EnvironmentFile=` in {manpage}`systemd.exec(5)` for quotes and backslashes.
      '';
    };

    tokenUrl = mkOption {
      type = baseUrl;
      default = "https://www.reddit.com";
      description = "Where Reddit hands out tokens. Only tests need anything else.";
    };

    listingUrl = mkOption {
      type = baseUrl;
      default = "https://oauth.reddit.com";
      description = "Where Reddit lists posts. Only tests need anything else.";
    };
  };

  config = lib.mkIf cfg.enable {
    systemd.services.siphon = {
      description = "Reddit to RSS daemon";
      wantedBy = [ "multi-user.target" ];
      # With RestartSec it stays below systemd's default limit, but a host can change that one.
      startLimitIntervalSec = 0;
      serviceConfig = hardening // {
        ExecStart = "${lib.getExe' cfg.package "siphon"} ${settings}";
        EnvironmentFile = cfg.environmentFile;
        StateDirectory = "siphon";
        StateDirectoryMode = "0700";
        Restart = "always";
        RestartSec = 30;
      };
    };

    systemd.services.siphon-check = {
      description = "Check whether Siphon is healthy";
      serviceConfig = hardening // {
        Type = "oneshot";
        TimeoutStartSec = "5min";
        # Any answer will do. Waits longer than RestartSec, and is a request of its own because curl would also repeat
        # one that is answered with 503.
        ExecStartPre = "${lib.getExe pkgs.curl} --silent --show-error --output /dev/null --max-time 10 --retry 8 --retry-delay 5 --retry-connrefused http://127.0.0.1:${toString cfg.port}/";
        ExecStart = "${lib.getExe pkgs.curl} --silent --show-error --fail-with-body --max-time 30 http://127.0.0.1:${toString cfg.port}/health";
      };
    };

    # Both times stand still while the machine sleeps, as Siphon's own do.
    systemd.timers.siphon-check = {
      description = "Check hourly whether Siphon is healthy";
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnBootSec = "10min";
        OnUnitActiveSec = "1h";
      };
    };
  };
}
