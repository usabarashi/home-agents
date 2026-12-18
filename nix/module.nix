{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.home-agents;
  databaseDirectory = if cfg.databasePath == null then null else builtins.dirOf cfg.databasePath;
  brokerDatabaseDirectory =
    if cfg.githubBroker.databasePath == "" then "/" else builtins.dirOf cfg.githubBroker.databasePath;
  brokerStateRoot = "${brokerDatabaseDirectory}/state";
  pathParts = value:
    builtins.filter (part: part != "" && part != ".") (lib.splitString "/" (toString value));
  normalizePath = value: "/" + lib.concatStringsSep "/" (pathParts value);
  hasParentSegment = value: builtins.any (part: part == "..") (lib.splitString "/" (toString value));
  isNormalAbsolutePath = value: lib.hasPrefix "/" (toString value) && !(hasParentSegment value);
  isCanonicalAbsolutePath = value: isNormalAbsolutePath value && normalizePath value == toString value;
  isWithinOrEqual = base: candidate:
    let
      baseNorm = normalizePath base;
      candidateNorm = normalizePath candidate;
    in
    baseNorm == "/" || baseNorm == candidateNorm || lib.hasPrefix "${baseNorm}/" candidateNorm;
  hasUnsafeUrlChar = value:
    builtins.any (char: lib.hasInfix char value) [ " " "\t" "\n" "\r" "\\" ];
  validHttpsOrigin = value:
    builtins.match "https://[^/?#@[:space:][:cntrl:]]+" value != null
    && !(hasUnsafeUrlChar value);
  loopbackUrlAuthority =
    "(${lib.concatStringsSep "|" (map lib.escapeRegex [ "127.0.0.1" "localhost" "::1" "[::1]" ])})(:[0-9]+)?";
  validMcpApiUrl = value:
    validHttpsOrigin value
    || builtins.match "http://${loopbackUrlAuthority}" value != null;
  loopbackHost =
    cfg.address == "127.0.0.1"
    || cfg.address == "localhost"
    || cfg.address == "::1"
    || cfg.address == "[::1]";
  loopbackMcpHost =
    cfg.mcp.address == "127.0.0.1"
    || cfg.mcp.address == "localhost"
    || cfg.mcp.address == "::1"
    || cfg.mcp.address == "[::1]";
  validRepositoryId = id: id != "." && id != ".." && builtins.match "[A-Za-z0-9._-]+" id != null;
  validRepositoryUrl = url:
    let
      matched = builtins.match "https://([^:/?#[:space:]]+)(:[0-9]+)?([/?#][^[:space:]]*)?" url;
      authority = if matched == null then null else builtins.head matched;
      portGroup = if matched == null then null else builtins.elemAt matched 1;
      port = if portGroup == null then 443 else builtins.fromJSON (builtins.substring 1 (builtins.stringLength portGroup - 1) portGroup);
    in
    lib.hasPrefix "https://" url
    && authority != null
    && authority != "."
    && authority != ".."
    && port > 0
    && port <= 65535
    && !(lib.hasInfix "@" url)
    && !(lib.hasInfix " " url)
    && !(lib.hasInfix "\t" url)
    && !(lib.hasInfix "\n" url)
    && !(lib.hasInfix "\r" url);
in
{
  imports = [
    (lib.mkRenamedOptionModule [ "services" "home-agents" "max_concurrency" ] [ "services" "home-agents" "maxConcurrency" ])
  ];

  options.services.home-agents = {
    enable = lib.mkEnableOption "home-agents task API";

    package = lib.mkOption {
      type = lib.types.package;
      description = "home-agents API package providing bin/home-agents-server.";
    };

    address = lib.mkOption {
      type = lib.types.str;
      default = "127.0.0.1";
      description = "Address for the Web API. Host allowlisting mitigates DNS rebinding but is not authentication; a non-loopback binding accepts unauthenticated task submission.";
    };

    port = lib.mkOption {
      type = lib.types.port;
      default = 8080;
      description = "TCP port for the Web API.";
    };

    home = lib.mkOption {
      type = lib.types.str;
      default = "/var/lib/home-agents";
      description = "Home directory for the dedicated service user. Pi auth and non-interactive 1Password authentication must be provisioned for this user separately.";
    };

    extraPackages = lib.mkOption {
      type = lib.types.listOf lib.types.package;
      default = [ ];
      description = "Additional packages placed on the service PATH.";
    };

    agentGhOpRef = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      description = "Optional op:// reference for Pi's GitHub credential wrapper. It is a reference, not a secret.";
    };

    workspaceRoot = lib.mkOption {
      type = lib.types.externalPath;
      default = "/var/lib/home-agents/workspace";
      description = "Working directory containing the repositories tasks may modify. Must be an absolute host path outside the Nix store.";
    };

    logRoot = lib.mkOption {
      type = lib.types.externalPath;
      default = "/var/lib/home-agents/logs";
      description = "Root for per-task JSONL logs and local-runner Pi session data. Must be an absolute host path outside the Nix store.";
    };

    databasePath = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = "${cfg.home}/state.db";
      description = "SQLite metadata database path. Set to null to keep task metadata in memory. The parent directory must exist and be writable; the default home is managed. A sibling `<path>.journal` directory holds pending metadata recovery. Startup marks persisted attempts in starting, running, or cancelling as interrupted after journal replay; queued attempts remain queued and are not dispatched. It does not relaunch tasks automatically.";
    };

    writeRepositories = lib.mkOption {
      type = lib.types.attrsOf lib.types.str;
      default = { };
      description = "Allowlisted write repositories keyed by the task-facing repository ID. Values must be HTTPS clone URLs. Checkout is implemented only for the local runner; the nspawn runner rejects repository requests.";
    };

    piPath = lib.mkOption {
      type = lib.types.str;
      default = "pi";
      description = "Absolute Pi executable path, or a command available on the service PATH.";
    };

    maxConcurrency = lib.mkOption {
      type = lib.types.ints.between 1 64;
      default = 2;
      description = "Maximum number of concurrently running tasks.";
    };

    cpu = lib.mkOption {
      type = lib.types.ints.positive;
      default = 2;
      description = "CPU limit reserved for the nspawn backend; ignored by the local runner.";
    };

    memory = lib.mkOption {
      type = lib.types.ints.positive;
      default = 4096;
      description = "Memory limit in MiB reserved for the nspawn backend; ignored by the local runner.";
    };

    timeout = lib.mkOption {
      type = lib.types.ints.positive;
      default = 1800;
      description = "Default task timeout in seconds.";
    };

    model = lib.mkOption {
      type = lib.types.str;
      default = "opencode-go/deepseek-v4.1-flash";
      description = "Default Pi model; a task may override it.";
    };

    runner = lib.mkOption {
      type = lib.types.enum [
        "local"
        "nspawn"
      ];
      default = "local";
      description = "Execution backend. The nspawn backend requires services.home-agents.containerHelper.";
    };

    user = lib.mkOption {
      type = lib.types.str;
      default = "home-agents";
      description = "Dedicated system user for the API and Pi processes.";
    };

    group = lib.mkOption {
      type = lib.types.str;
      default = "home-agents";
      description = "Group for the dedicated system user.";
    };

    allowedHosts = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Additional host:port values for the HTTP Host allowlist.";
    };
    mcp = {
      enable = lib.mkEnableOption "the MCP adapter";
      package = lib.mkOption {
        type = lib.types.nullOr lib.types.package;
        default = null;
        description = "MCP adapter package providing bin/home-agents-mcp-adapter.";
      };
      address = lib.mkOption {
        type = lib.types.str;
        default = "127.0.0.1";
        description = "Address for the MCP adapter. A non-loopback binding accepts unauthenticated task submission unless a separate authentication layer is used.";
      };
      port = lib.mkOption {
        type = lib.types.port;
        default = 8090;
        description = "TCP port for the MCP adapter.";
      };
      allowedHosts = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        description = "Allowed Host header values for DNS rebinding protection when the MCP adapter listens on a non-loopback address.";
      };
      apiUrl = lib.mkOption {
        type = lib.types.str;
        default = "http://127.0.0.1:${toString cfg.port}";
        description = "HTTP API base URL used by the MCP adapter.";
      };
      clientLabel = lib.mkOption {
        type = lib.types.str;
        default = "mcp-adapter";
        description = "Self-declared client label sent to the HTTP API.";
      };
      apiTimeoutMs = lib.mkOption {
        type = lib.types.ints.positive;
        default = 10000;
        description = "HTTP API request timeout in milliseconds.";
      };
      startTimeoutMs = lib.mkOption {
        type = lib.types.ints.positive;
        default = 180000;
        description = "start_task request timeout in milliseconds; checkout may take longer than other API calls.";
      };
      sessionTtlMs = lib.mkOption {
        type = lib.types.ints.positive;
        default = 300000;
        description = "Idle MCP session lifetime in milliseconds.";
      };
      maxSessions = lib.mkOption {
        type = lib.types.ints.positive;
        default = 100;
        description = "Maximum concurrent MCP sessions.";
      };
    };

    githubBroker = {
      enable = lib.mkEnableOption "the GitHub repository broker";
      mode = lib.mkOption {
        type = lib.types.enum [ "public-read-only" "gateway-publication" ];
        default = "gateway-publication";
        description = "Broker capability mode. public-read-only resolves public repositories anonymously; gateway-publication delegates reads and typed publication operations to the external credential gateway.";
      };
      gatewayUrl = lib.mkOption {
        type = lib.types.str;
        default = "";
        description = "HTTPS base URL of the credential gateway used in gateway-publication mode.";
      };
      gatewayCaFile = lib.mkOption {
        type = lib.types.str;
        default = "";
        description = "Runtime CA certificate path for gateway-publication mode.";
      };
      gatewayClientCertificateFile = lib.mkOption {
        type = lib.types.str;
        default = "";
        description = "Runtime broker-only mTLS client certificate path for gateway-publication mode.";
      };
      gatewayClientKeyFile = lib.mkOption {
        type = lib.types.str;
        default = "";
        description = "Runtime broker-only mTLS client private key path for gateway-publication mode.";
      };
      gatewayPublicationRepositoryIds = lib.mkOption {
        type = lib.types.listOf lib.types.ints.positive;
        default = [ ];
        description = "Immutable repository IDs eligible for gateway publication in gateway-publication mode.";
      };
      apiBaseUrl = lib.mkOption {
        type = lib.types.str;
        default = "https://api.github.com";
        description = "HTTPS GitHub API base URL.";
      };
      databasePath = lib.mkOption {
        type = lib.types.str;
        default = "/var/lib/home-agents-github-broker/broker.db";
        description = "Broker-owned SQLite database for bindings, publications, and approvals.";
      };
      socketDirectory = lib.mkOption {
        type = lib.types.str;
        default = "/run/home-agents-github-broker";
        description = "Directory containing the request and operator sockets. The broker UID owns it and the broker group can access it.";
      };
      user = lib.mkOption {
        type = lib.types.str;
        default = "home-agents-github-broker";
        description = "Dedicated system user for the GitHub broker.";
      };
      group = lib.mkOption {
        type = lib.types.str;
        default = "home-agents-github-broker";
        description = "Dedicated group for the GitHub broker and API socket access.";
      };
      operatorUser = lib.mkOption {
        type = lib.types.str;
        default = "root";
        description = "System user allowed to connect to the operator socket and run home-agents-github-operator.";
      };
    };

    githubGateway = {
      enable = lib.mkEnableOption "the external GitHub credential gateway consumer mode";
      url = lib.mkOption {
        type = lib.types.str;
        default = "";
        description = "Configurable HTTPS base URL of the external GitHub credential gateway. The gateway implementation is not owned by this repository.";
      };
      caFile = lib.mkOption {
        type = lib.types.str;
        default = "";
        description = "Absolute path to the CA certificate used to verify the gateway TLS server.";
      };
      clientCertificateFile = lib.mkOption {
        type = lib.types.str;
        default = "";
        description = "Absolute path to the workload-identity client certificate presented to the gateway.";
      };
      clientKeyFile = lib.mkOption {
        type = lib.types.str;
        default = "";
        description = "Absolute path to the workload-identity client private key presented to the gateway.";
      };
    };

    containerHelper = {
      enable = lib.mkEnableOption "the root container helper";
      socketPath = lib.mkOption {
        type = lib.types.str;
        default = "/run/home-agents/helper.sock";
        description = "Unix socket used by the API to reach the root container helper.";
      };
      rootfs = lib.mkOption {
        type = lib.types.nullOr (lib.types.either lib.types.pathInStore lib.types.externalPath);
        default = null;
        description = "Prepared nspawn root filesystem. Required when the helper is enabled. Must be an absolute path; pass a string path for a runtime filesystem outside the Nix store, or a store path/derivation for an immutable image.";
      };
      workspaceRoot = lib.mkOption {
        type = lib.types.externalPath;
        default = "/var/lib/home-agents-helper";
        description = "Root-owned parent for task workspaces created by the helper. The API user must not be able to replace it. Must be an absolute host path outside the Nix store.";
      };
      store = lib.mkOption {
        type = lib.types.str;
        default = "/nix/store";
        description = "Host store bound read-only into the container.";
      };
      timeoutSeconds = lib.mkOption {
        type = lib.types.ints.between 1 3600;
        default = 30;
        description = "Per-request helper deadline in seconds.";
      };
    };
  };

  config = lib.mkIf cfg.enable {
    assertions = [
      {
        assertion = cfg.user != "root";
        message = "services.home-agents.user must not be root.";
      }
      {
        assertion = cfg.group != "root";
        message = "services.home-agents.group must not be root.";
      }
      {
        assertion = cfg.runner == "local" || cfg.containerHelper.enable;
        message = "The nspawn runner requires services.home-agents.containerHelper.enable.";
      }
      {
        assertion = loopbackHost || cfg.allowedHosts != [ ];
        message = "A non-loopback API address requires services.home-agents.allowedHosts.";
      }
      {
        assertion = builtins.all (host: lib.trim host != "" && !(lib.hasInfix "," host)) cfg.allowedHosts;
        message = "services.home-agents.allowedHosts entries must be non-empty and must not contain commas.";
      }
      {
        assertion = !cfg.mcp.enable || cfg.mcp.package != null;
        message = "services.home-agents.mcp.package is required when the MCP adapter is enabled.";
      }
      {
        assertion = !cfg.mcp.enable || validMcpApiUrl cfg.mcp.apiUrl;
        message = "services.home-agents.mcp.apiUrl must be an HTTPS origin, or an HTTP origin on a loopback host, without a path, userinfo, query, fragment, or whitespace.";
      }
      {
        assertion = !(cfg.mcp.enable && cfg.mcp.port == cfg.port);
        message = "services.home-agents.mcp.port must be distinct from services.home-agents.port when MCP is enabled.";
      }
      {
        assertion =
          !cfg.mcp.enable
          || loopbackMcpHost
          || (
            cfg.mcp.allowedHosts != [ ]
            && builtins.all (host: lib.trim host != "" && !(lib.hasInfix "," host)) cfg.mcp.allowedHosts
          );
        message = "A non-loopback services.home-agents.mcp.address requires services.home-agents.mcp.allowedHosts.";
      }
      {
        assertion = !cfg.mcp.enable || builtins.all (host: lib.trim host != "" && !(lib.hasInfix "," host)) cfg.mcp.allowedHosts;
        message = "services.home-agents.mcp.allowedHosts entries must be non-empty and must not contain commas.";
      }
      {
        assertion = !cfg.containerHelper.enable || cfg.containerHelper.rootfs != null;
        message = "services.home-agents.containerHelper.rootfs is required when the helper is enabled.";
      }
      {
        assertion =
          builtins.all
            (id: validRepositoryId id && validRepositoryUrl cfg.writeRepositories.${id})
            (lib.attrNames cfg.writeRepositories);
        message = "services.home-agents.writeRepositories keys must match [A-Za-z0-9._-]+ (not . or ..) and values must be HTTPS URLs without userinfo.";
      }
      {
        assertion = !cfg.containerHelper.enable || lib.hasPrefix "/" cfg.piPath;
        message = "services.home-agents.piPath must be absolute when the container helper is enabled.";
      }
      {
        assertion =
          !cfg.containerHelper.enable
          || normalizePath cfg.containerHelper.workspaceRoot != "/";
        message = "services.home-agents.containerHelper.workspaceRoot must not be /.";
      }
      {
        assertion =
          !cfg.containerHelper.enable
          || (
            let
              parts = value:
                builtins.filter (part: part != "" && part != ".") (lib.splitString "/" (toString value));
              normalize = value: "/" + lib.concatStringsSep "/" (parts value);
              isNormal = value: lib.hasPrefix "/" (toString value) && !(builtins.any (part: part == "..") (parts value));
              path = normalize cfg.containerHelper.workspaceRoot;
              userPaths = map normalize (
                [
                  cfg.home
                  cfg.workspaceRoot
                  cfg.logRoot
                ]
                ++ lib.optional (databaseDirectory != null) databaseDirectory
              );
            in
            isNormal cfg.containerHelper.workspaceRoot
            && builtins.all (userPath: isNormal userPath) (
              [
                cfg.home
                cfg.workspaceRoot
                cfg.logRoot
              ]
              ++ lib.optional (databaseDirectory != null) databaseDirectory
            )
            && builtins.all
              (userPath:
                path != userPath
                && userPath != "/"
                && !lib.hasPrefix "${userPath}/" path)
              userPaths
          );
        message = "services.home-agents.containerHelper.workspaceRoot must not be equal to or under a user-writable directory.";
      }
      {
        assertion =
          !cfg.containerHelper.enable
          || (
            builtins.dirOf cfg.containerHelper.socketPath == "/run/home-agents"
            && builtins.baseNameOf cfg.containerHelper.socketPath != ""
            && builtins.baseNameOf cfg.containerHelper.socketPath != "."
            && builtins.baseNameOf cfg.containerHelper.socketPath != ".."
          );
        message = "services.home-agents.containerHelper.socketPath must name one file directly under /run/home-agents.";
      }

      {
        assertion =
          !cfg.githubBroker.enable
          || cfg.githubBroker.mode != "public-read-only"
          || (
            cfg.githubBroker.gatewayUrl == ""
            && cfg.githubBroker.gatewayCaFile == ""
            && cfg.githubBroker.gatewayClientCertificateFile == ""
            && cfg.githubBroker.gatewayClientKeyFile == ""
            && cfg.githubBroker.gatewayPublicationRepositoryIds == [ ]
          );
        message = "services.home-agents.githubBroker public-read-only mode must not set gateway publication settings.";
      }



      {
        assertion = !cfg.githubBroker.enable || cfg.githubBroker.user != "root";
        message = "services.home-agents.githubBroker.user must not be root.";
      }
      {
        assertion = !cfg.githubBroker.enable || cfg.githubBroker.group != "root";
        message = "services.home-agents.githubBroker.group must not be root.";
      }
      {
        assertion = !cfg.githubBroker.enable || cfg.githubBroker.group != cfg.group;
        message = "services.home-agents.githubBroker.group must be distinct from services.home-agents.group.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || (
            lib.hasPrefix "https://" cfg.githubBroker.apiBaseUrl
            && validHttpsOrigin cfg.githubBroker.apiBaseUrl
          );
        message = "services.home-agents.githubBroker.apiBaseUrl must be an HTTPS origin without a path, userinfo, query, fragment, or whitespace.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || (
            cfg.githubBroker.user != cfg.user
            && (cfg.githubBroker.mode == "public-read-only" || (cfg.githubBroker.operatorUser != cfg.user && cfg.githubBroker.user != cfg.githubBroker.operatorUser))
          );
        message = "services.home-agents.githubBroker user, operatorUser (when operator socket is enabled), and API user must be distinct.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || (
            lib.hasPrefix "/" cfg.githubBroker.databasePath
            && isNormalAbsolutePath cfg.githubBroker.socketDirectory
            && cfg.githubBroker.socketDirectory != "/run/"
            && lib.hasPrefix "/run/" cfg.githubBroker.socketDirectory
          );
        message = "services.home-agents.githubBroker.databasePath and socketDirectory must be absolute and socketDirectory must be under /run.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || (
            let
              path = cfg.githubBroker.databasePath;
              userWritable =
                [
                  cfg.home
                  cfg.workspaceRoot
                  cfg.logRoot
                ]
                ++ lib.optional (cfg.databasePath != null) (builtins.dirOf cfg.databasePath);
            in
            isCanonicalAbsolutePath path
            && !(lib.hasSuffix "/" path)
            && brokerDatabaseDirectory != "/"
            && !(lib.hasPrefix "/nix/store/" (normalizePath path))
            && !(builtins.any (base: isWithinOrEqual base path) userWritable)
            && (cfg.databasePath == null || normalizePath path != normalizePath cfg.databasePath)
          );
        message = "services.home-agents.githubBroker.databasePath must be an absolute file path outside user-writable directories and the Nix store, with a dedicated parent directory.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || !(isWithinOrEqual "/run/home-agents" cfg.githubBroker.socketDirectory);
        message = "services.home-agents.githubBroker.socketDirectory must not overlap /run/home-agents reserved for the container helper.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || cfg.githubBroker.mode != "gateway-publication"
          || (
            cfg.githubBroker.gatewayUrl != ""
            && cfg.githubBroker.gatewayCaFile != ""
            && cfg.githubBroker.gatewayClientCertificateFile != ""
            && cfg.githubBroker.gatewayClientKeyFile != ""
            && cfg.githubBroker.gatewayPublicationRepositoryIds != [ ]
          );
        message = "services.home-agents.githubBroker gateway-publication mode requires gateway settings and publication repository IDs.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || cfg.githubBroker.mode != "gateway-publication"
          || (
            lib.hasPrefix "https://" cfg.githubBroker.gatewayUrl
            && validHttpsOrigin cfg.githubBroker.gatewayUrl
          );
        message = "services.home-agents.githubBroker.gatewayUrl must be an HTTPS origin without a path, userinfo, query, fragment, or whitespace.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || cfg.githubBroker.mode != "gateway-publication"
          || (
            let
              validRuntimeFile = value:
                value != ""
                && lib.hasPrefix "/" value
                && !(lib.hasPrefix "/nix/store/" value);
            in
            validRuntimeFile cfg.githubBroker.gatewayCaFile
            && validRuntimeFile cfg.githubBroker.gatewayClientCertificateFile
            && validRuntimeFile cfg.githubBroker.gatewayClientKeyFile
          );
        message = "services.home-agents.githubBroker gateway certificate paths must be absolute runtime paths outside the Nix store.";
      }
      {
        assertion = !(cfg.githubBroker.enable && cfg.githubGateway.enable);
        message = "services.home-agents.githubBroker and githubGateway are mutually exclusive; the gateway mode must not run the local broker.";
      }
      {
        assertion =
          !cfg.githubGateway.enable
          || (
            lib.hasPrefix "https://" cfg.githubGateway.url
            && validHttpsOrigin cfg.githubGateway.url
          );
        message = "services.home-agents.githubGateway.url must be an HTTPS origin without a path, userinfo, query, fragment, or whitespace.";
      }
      {
        assertion =
          !cfg.githubGateway.enable
          || (
            let
              validRuntimeFile = value:
                value != ""
                && lib.hasPrefix "/" value
                && !(lib.hasPrefix "/nix/store/" value);
            in
            validRuntimeFile cfg.githubGateway.caFile
            && validRuntimeFile cfg.githubGateway.clientCertificateFile
            && validRuntimeFile cfg.githubGateway.clientKeyFile
          );
        message = "services.home-agents.githubGateway certificate paths must be absolute runtime paths outside the Nix store.";
      }
    ];

    warnings =
      lib.optional (cfg.runner == "local" && (cfg.cpu != 2 || cfg.memory != 4096))
        "services.home-agents.cpu and .memory are ignored by the local runner; they apply to the nspawn backend.";

    users.groups = lib.mkMerge [
      (lib.mkIf (cfg.group != "root") { ${cfg.group} = { }; })
      (lib.mkIf (cfg.githubBroker.enable && cfg.githubBroker.group != "root" && cfg.githubBroker.group != cfg.group) {
        ${cfg.githubBroker.group} = { };
      })
    ];
    users.users = lib.mkMerge [
      (lib.mkIf (cfg.user != "root") {
        ${cfg.user} = {
          isSystemUser = true;
          group = cfg.group;
          home = cfg.home;
          createHome = false;
          extraGroups = lib.optional (cfg.githubBroker.enable && cfg.githubBroker.group != cfg.group) cfg.githubBroker.group;
        };
      })
      (lib.mkIf (cfg.githubBroker.enable && cfg.githubBroker.user != "root" && cfg.githubBroker.user != cfg.user) {
        ${cfg.githubBroker.user} = {
          isSystemUser = true;
          group = cfg.githubBroker.group;
          home = brokerDatabaseDirectory;
          createHome = false;
        };
      })
    ];

    systemd.tmpfiles.rules = [
      (if cfg.githubBroker.enable then "d ${cfg.home} 0710 ${cfg.user} ${cfg.githubBroker.group} -" else "d ${cfg.home} 0700 ${cfg.user} ${cfg.group} -")
      (if cfg.githubBroker.enable then "d ${cfg.workspaceRoot} 2770 ${cfg.user} ${cfg.githubBroker.group} -" else "d ${cfg.workspaceRoot} 0750 ${cfg.user} ${cfg.group} -")
      "d ${cfg.logRoot} 0750 ${cfg.user} ${cfg.group} -"
    ]
    ++ lib.optional cfg.containerHelper.enable "d /run/home-agents 0750 root ${cfg.group} -"
    ++ lib.optional cfg.containerHelper.enable "d ${cfg.containerHelper.workspaceRoot} 0700 root root -"
    ++ lib.optionals cfg.githubBroker.enable [
      "z ${cfg.home} 0710 ${cfg.user} ${cfg.githubBroker.group} -"
      "z ${cfg.workspaceRoot} 2770 ${cfg.user} ${cfg.githubBroker.group} -"
      "d ${brokerDatabaseDirectory} 0700 ${cfg.githubBroker.user} ${cfg.githubBroker.group} -"
      "d ${brokerStateRoot} 0700 ${cfg.githubBroker.user} ${cfg.githubBroker.group} -"
      "d ${cfg.githubBroker.socketDirectory} 0750 ${cfg.githubBroker.user} ${cfg.githubBroker.group} -"
    ];

    systemd.sockets.home-agents-container-helper = lib.mkIf cfg.containerHelper.enable {
      description = "home-agents container helper socket";
      wantedBy = [ "sockets.target" ];
      listenStreams = [ cfg.containerHelper.socketPath ];
      socketConfig = {
        SocketMode = "0660";
        SocketUser = "root";
        SocketGroup = cfg.group;
        RemoveOnStop = true;
      };
    };

    systemd.services.home-agents-container-helper = lib.mkIf cfg.containerHelper.enable {
      description = "home-agents root container helper";
      after = [ "systemd-tmpfiles-setup.service" ];
      serviceConfig = {
        ExecStart = pkgs.writeShellScript "home-agents-container-helper" ''
          set -euo pipefail
          uid="$(${pkgs.coreutils}/bin/id -u -- ${lib.escapeShellArg cfg.user})"
          gid="$(${pkgs.getent}/bin/getent group ${lib.escapeShellArg cfg.group} | ${pkgs.coreutils}/bin/cut -d: -f3)"
          case "$uid" in
            ""|*[!0-9]*) echo "cannot resolve helper user" >&2; exit 1 ;;
          esac
          case "$gid" in
            ""|*[!0-9]*) echo "cannot resolve helper group" >&2; exit 1 ;;
          esac
          export HOME_AGENTS_HELPER_UID="$uid" HOME_AGENTS_HELPER_GID="$gid"
          exec ${cfg.package}/bin/home-agents-container-helper
        '';
        User = "root";
        Group = "root";
        Restart = "on-failure";
        KillMode = "process";
      };
      environment = {
        HOME_AGENTS_HELPER_SOCKET = cfg.containerHelper.socketPath;
        HOME_AGENTS_HELPER_LISTEN_FD = "3";
        HOME_AGENTS_HELPER_RECORDER = "${cfg.package}/bin/home-agents-container-helper";
        HOME_AGENTS_HELPER_WORKSPACE_ROOT = cfg.containerHelper.workspaceRoot;
        HOME_AGENTS_HELPER_ROOTFS = toString cfg.containerHelper.rootfs;
        HOME_AGENTS_HELPER_PI = cfg.piPath;
        HOME_AGENTS_HELPER_MODEL = cfg.model;
        HOME_AGENTS_HELPER_STORE = cfg.containerHelper.store;
        HOME_AGENTS_HELPER_TIMEOUT_SECONDS = toString cfg.containerHelper.timeoutSeconds;
      };
    };

    systemd.services.home-agents-mcp = lib.mkIf cfg.mcp.enable {
      description = "home-agents MCP adapter";
      wantedBy = [ "multi-user.target" ];
      after = [ "home-agents.service" ];
      wants = [ "home-agents.service" ];
      serviceConfig = {
        ExecStart = "${cfg.mcp.package}/bin/home-agents-mcp-adapter";
        User = cfg.user;
        Group = cfg.group;
        Restart = "on-failure";
        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
      };
      environment = {
        HOME_AGENTS_API_URL = cfg.mcp.apiUrl;
        HOME_AGENTS_CLIENT_LABEL = cfg.mcp.clientLabel;
        HOME_AGENTS_MCP_HOST = cfg.mcp.address;
        HOME_AGENTS_MCP_ALLOWED_HOSTS = lib.concatStringsSep "," cfg.mcp.allowedHosts;
        HOME_AGENTS_MCP_PORT = toString cfg.mcp.port;
        HOME_AGENTS_API_TIMEOUT_MS = toString cfg.mcp.apiTimeoutMs;
        HOME_AGENTS_START_TIMEOUT_MS = toString cfg.mcp.startTimeoutMs;
        HOME_AGENTS_MCP_SESSION_TTL_MS = toString cfg.mcp.sessionTtlMs;
        HOME_AGENTS_MCP_MAX_SESSIONS = toString cfg.mcp.maxSessions;
      };
    };

    systemd.services.home-agents-github-broker = lib.mkIf cfg.githubBroker.enable {
      description = "home-agents GitHub repository broker";
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" "systemd-tmpfiles-setup.service" ];
      serviceConfig = {
        ExecStart = pkgs.writeShellScript "home-agents-github-broker" ''
          set -euo pipefail
          request_uid="$(${pkgs.coreutils}/bin/id -u -- ${lib.escapeShellArg cfg.user})"
          case "$request_uid" in
            ""|*[!0-9]*) echo "cannot resolve home-agents API user" >&2; exit 1 ;;
          esac
          export HOME_AGENTS_GITHUB_REQUEST_UID="$request_uid"
          ${lib.optionalString (cfg.githubBroker.mode != "public-read-only") ''
            operator_uid="$(${pkgs.coreutils}/bin/id -u -- ${lib.escapeShellArg cfg.githubBroker.operatorUser})"
            case "$operator_uid" in
              ""|*[!0-9]*) echo "cannot resolve GitHub broker operator user" >&2; exit 1 ;;
            esac
            export HOME_AGENTS_GITHUB_OPERATOR_UID="$operator_uid"
          ''}
          exec ${cfg.package}/bin/home-agents-github-broker
        '';
        User = cfg.githubBroker.user;
        Group = cfg.githubBroker.group;
        Restart = "on-failure";
        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectControlGroups = true;
        RestrictSUIDSGID = true;
        RestrictRealtime = true;
        RestrictAddressFamilies = [ "AF_UNIX" "AF_INET" "AF_INET6" ];
        LimitCORE = 0;
        UMask = "0007";
        ReadWritePaths = [
          cfg.githubBroker.socketDirectory
          brokerDatabaseDirectory
          brokerStateRoot
          cfg.workspaceRoot
        ];
      };
      path = [
        pkgs.coreutils
        pkgs.bash
        pkgs.curl
        pkgs.git
      ];
      environment = {
        HOME_AGENTS_GITHUB_BROKER_MODE = cfg.githubBroker.mode;
        HOME_AGENTS_GITHUB_BROKER_DB = cfg.githubBroker.databasePath;
        HOME_AGENTS_GITHUB_REQUEST_SOCKET = "${cfg.githubBroker.socketDirectory}/request.sock";
        HOME_AGENTS_GITHUB_API_BASE_URL = cfg.githubBroker.apiBaseUrl;
        HOME_AGENTS_GITHUB_CHECKOUT_ROOT = cfg.workspaceRoot;
        HOME_AGENTS_GITHUB_STATE_ROOT = brokerStateRoot;
        HOME_AGENTS_GITHUB_CURL = "${pkgs.curl}/bin/curl";
      } // lib.optionalAttrs (cfg.githubBroker.mode != "public-read-only") {
        HOME_AGENTS_GITHUB_OPERATOR_SOCKET = "${cfg.githubBroker.socketDirectory}/operator.sock";
      } // lib.optionalAttrs (cfg.githubBroker.mode == "gateway-publication") {
        HOME_AGENTS_GITHUB_GATEWAY_URL = cfg.githubBroker.gatewayUrl;
        HOME_AGENTS_GITHUB_GATEWAY_CA_FILE = cfg.githubBroker.gatewayCaFile;
        HOME_AGENTS_GITHUB_GATEWAY_CLIENT_CERT_FILE = cfg.githubBroker.gatewayClientCertificateFile;
        HOME_AGENTS_GITHUB_GATEWAY_CLIENT_KEY_FILE = cfg.githubBroker.gatewayClientKeyFile;
        HOME_AGENTS_GITHUB_GATEWAY_CURL = "${pkgs.curl}/bin/curl";
        HOME_AGENTS_GITHUB_GATEWAY_GIT = "${pkgs.git}/bin/git";
        HOME_AGENTS_GITHUB_GATEWAY_PUBLICATION_REPOSITORY_IDS = builtins.toJSON cfg.githubBroker.gatewayPublicationRepositoryIds;
      };
    };

    systemd.services.home-agents = {
      description = "home-agents task API";
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" ] ++ lib.optional cfg.containerHelper.enable "home-agents-container-helper.socket" ++ lib.optional cfg.githubBroker.enable "home-agents-github-broker.service";
      requires = lib.optional cfg.containerHelper.enable "home-agents-container-helper.socket";
      wants = lib.optional cfg.githubBroker.enable "home-agents-github-broker.service";
      serviceConfig = {
        ExecStart = "${cfg.package}/bin/home-agents-server";
        User = cfg.user;
        Group = cfg.group;
        Restart = "on-failure";
        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
        RestrictSUIDSGID = true;
        ReadWritePaths =
          [
            cfg.workspaceRoot
            cfg.logRoot
            cfg.home
          ]
          ++ lib.optional (databaseDirectory != null) databaseDirectory;
      };
      path = [
        pkgs.coreutils
        pkgs.bash
        pkgs.git
        pkgs.openssh
      ]
      ++ lib.optionals cfg.githubGateway.enable [ pkgs.curl ]
      ++ cfg.extraPackages;
      environment = {
        HOME_AGENTS_HOST = cfg.address;
        HOME_AGENTS_PORT = toString cfg.port;
        HOME = cfg.home;
        HOME_AGENTS_WORKSPACE = cfg.workspaceRoot;
        HOME_AGENTS_LOG_ROOT = cfg.logRoot;
        HOME_AGENTS_PI_PATH = cfg.piPath;
        HOME_AGENTS_MODEL = cfg.model;
        HOME_AGENTS_MAX_CONCURRENCY = toString cfg.maxConcurrency;
        HOME_AGENTS_TIMEOUT_SECONDS = toString cfg.timeout;
        HOME_AGENTS_ALLOWED_HOSTS = lib.concatStringsSep "," cfg.allowedHosts;
        HOME_AGENTS_WRITE_REPOSITORIES = builtins.toJSON cfg.writeRepositories;
        HOME_AGENTS_REPOSITORY_CLONE = if cfg.runner == "local" then "1" else "0";
      }
      // lib.optionalAttrs (cfg.runner == "nspawn" && cfg.containerHelper.enable) {
        HOME_AGENTS_HELPER_SOCKET = cfg.containerHelper.socketPath;
      }
      // lib.optionalAttrs (cfg.databasePath != null) {
        HOME_AGENTS_DATABASE = cfg.databasePath;
      }
      // lib.optionalAttrs (cfg.agentGhOpRef != null) {
        AGENT_GH_OP_REF = cfg.agentGhOpRef;
      }
      // lib.optionalAttrs cfg.githubBroker.enable {
        HOME_AGENTS_GITHUB_REQUEST_SOCKET = "${cfg.githubBroker.socketDirectory}/request.sock";
        HOME_AGENTS_GITHUB_LEASE_SECONDS = "60";
      }
      // lib.optionalAttrs cfg.githubGateway.enable {
        HOME_AGENTS_GITHUB_GATEWAY_URL = cfg.githubGateway.url;
        HOME_AGENTS_GITHUB_GATEWAY_CA_FILE = cfg.githubGateway.caFile;
        HOME_AGENTS_GITHUB_GATEWAY_CLIENT_CERT_FILE = cfg.githubGateway.clientCertificateFile;
        HOME_AGENTS_GITHUB_GATEWAY_CLIENT_KEY_FILE = cfg.githubGateway.clientKeyFile;
        HOME_AGENTS_GITHUB_GATEWAY_CURL = "${pkgs.curl}/bin/curl";
        HOME_AGENTS_GITHUB_GATEWAY_GIT = "${pkgs.git}/bin/git";
      };
    };
  };
}
