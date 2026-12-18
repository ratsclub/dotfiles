# Reusable module for the DeepSeek harness web UI (`dsh web`).
#
# The package comes from github:numtide/llm-agents.nix; apply its
# `overlays.shared-nixpkgs` overlay so `pkgs.llm-agents.dsh` exists.
{
  config,
  lib,
  pkgs,
  ...
}:

with lib;

let
  cfg = config.services.dsh;
in
{
  options.services.dsh = {
    enable = mkEnableOption "the DeepSeek harness web UI (dsh)";

    package = mkOption {
      type = types.package;
      default = pkgs.llm-agents.dsh;
      description = "The dsh package to run.";
    };

    user = mkOption {
      type = types.str;
      default = "dsh";
      description = "System user running the dsh service.";
    };

    group = mkOption {
      type = types.str;
      default = "dsh";
      description = "System group running the dsh service.";
    };

    stateDir = mkOption {
      type = types.path;
      default = "/var/lib/dsh";
      description = "State directory (DSH_HOME) holding sessions, profiles and credentials.";
    };

    workspaceDir = mkOption {
      type = types.path;
      default = "${cfg.stateDir}/workspace";
      description = "Workspace directory used as the service working directory.";
    };

    host = mkOption {
      type = types.str;
      default = "127.0.0.1";
      description = "Concrete local IP address to bind to. Wildcards are rejected by dsh.";
    };

    port = mkOption {
      type = types.port;
      default = 3080;
      description = "Port to listen on.";
    };

    publicUrl = mkOption {
      type = types.nullOr types.str;
      default = null;
      example = "http://example.com:3080";
      description = "Public base URL advertised by dsh.";
    };

    trustedHosts = mkOption {
      type = types.listOf types.str;
      default = [ ];
      description = "Hosts (optionally with :port) accepted in the Host header.";
    };

    openFirewall = mkOption {
      type = types.bool;
      default = false;
      description = "Whether to open the firewall for the listening port.";
    };

    environment = mkOption {
      type = types.attrsOf types.str;
      default = { };
      example = literalExpression ''{ FOO = "bar"; }'';
      description = "Extra environment variables passed to dsh.";
    };

    environmentFile = mkOption {
      type = types.nullOr types.path;
      default = null;
      description = "Optional file of environment variables to source at startup.";
    };

    extraArgs = mkOption {
      type = types.listOf types.str;
      default = [ ];
      description = "Extra command line arguments appended to dsh web.";
    };

    extraPackages = mkOption {
      type = types.listOf types.package;
      default = with pkgs; [
        bash
        bzip2
        cacert
        coreutils
        curl
        diffutils
        fd
        file
        findutils
        gawk
        gcc
        git
        gnugrep
        gnumake
        gnused
        gzip
        jq
        less
        nodejs
        openssh
        patch
        pkg-config
        pnpm
        procps
        python3
        ripgrep
        gnutar
        unzip
        wget
        which
        xz
        zip
        bubblewrap
      ];
      description = "Extra packages added to the service PATH.";
    };
  };

  config = mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.host != "0.0.0.0" && cfg.host != "::";
        message = ''
          services.dsh.host must be a concrete local IP address:
          `dsh web --host` rejects wildcard bind addresses (0.0.0.0 and ::).
        '';
      }
    ];

    users.users."${cfg.user}" = {
      home = cfg.stateDir;
      isSystemUser = true;
      group = cfg.group;
    };

    users.groups."${cfg.group}" = { };

    systemd.tmpfiles.rules = [
      "d ${cfg.stateDir} 0700 ${cfg.user} ${cfg.group} - -"
      "d ${cfg.workspaceDir} 0700 ${cfg.user} ${cfg.group} - -"
    ];

    networking.firewall.allowedTCPPorts = mkIf cfg.openFirewall [ cfg.port ];

    systemd.services.dsh = {
      description = "DeepSeek harness web UI";
      wantedBy = [ "multi-user.target" ];
      after = [ "network-online.target" ];
      wants = [ "network-online.target" ];

      environment = {
        DSH_HOME = cfg.stateDir;
        HOME = cfg.stateDir;
      }
      // cfg.environment;

      path = cfg.extraPackages;

      serviceConfig = {
        ExecStart = escapeShellArgs (
          [
            (getExe cfg.package)
            "web"
            "--no-open"
            "--host"
            cfg.host
            "--port"
            (toString cfg.port)
          ]
          ++ optionals (cfg.publicUrl != null) [
            "--public-url"
            cfg.publicUrl
          ]
          ++ concatMap (host: [
            "--trusted-host"
            host
          ]) cfg.trustedHosts
          ++ cfg.extraArgs
        );
        User = cfg.user;
        Group = cfg.group;
        WorkingDirectory = cfg.workspaceDir;
        Restart = "on-failure";
        RestartSec = "5s";
        UMask = "0077";
        EnvironmentFile = optionals (cfg.environmentFile != null) [ cfg.environmentFile ];
      };
    };
  };
}
