{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.inner-loop;
  databaseDirectory = if cfg.databasePath == null then null else builtins.dirOf cfg.databasePath;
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
  options.services.inner-loop = {
    enable = lib.mkEnableOption "inner-loop task API";

    package = lib.mkOption {
      type = lib.types.package;
      description = "inner-loop API package providing bin/inner-loop-server.";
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
      default = "/var/lib/inner-loop";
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
      type = lib.types.path;
      default = "/var/lib/inner-loop/workspace";
      description = "Working directory containing the repositories tasks may modify.";
    };

    logRoot = lib.mkOption {
      type = lib.types.path;
      default = "/var/lib/inner-loop/logs";
      description = "Root for per-task JSONL logs and local-runner Pi session data.";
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

    max_concurrency = lib.mkOption {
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
      description = "Execution backend. The nspawn backend requires services.inner-loop.containerHelper.";
    };

    user = lib.mkOption {
      type = lib.types.str;
      default = "inner-loop";
      description = "Dedicated system user for the API and Pi processes.";
    };

    group = lib.mkOption {
      type = lib.types.str;
      default = "inner-loop";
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
        description = "MCP adapter package providing bin/inner-loop-mcp-adapter.";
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
        type = lib.types.enum [ "github-app" "public-read-only" "gateway-publication" ];
        default = "github-app";
        description = "Broker capability mode. public-read-only resolves public repositories anonymously; gateway-publication delegates reads and typed publication operations to the external credential gateway without holding a GitHub App key.";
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
      appId = lib.mkOption {
        type = lib.types.nullOr lib.types.ints.positive;
        default = null;
        description = "GitHub App ID used to sign App JWTs.";
      };
      allowedInstallations = lib.mkOption {
        type = lib.types.listOf (lib.types.submodule {
          options = {
            installationId = lib.mkOption {
              type = lib.types.ints.positive;
              description = "GitHub App installation ID.";
            };
            accountId = lib.mkOption {
              type = lib.types.ints.positive;
              description = "GitHub account ID owning the installation.";
            };
            accountLogin = lib.mkOption {
              type = lib.types.str;
              description = "GitHub account login owning the installation.";
            };
          };
        });
        default = [ ];
        description = "Deployment-wide GitHub App installations authorized to resolve repositories.";
      };
      apiBaseUrl = lib.mkOption {
        type = lib.types.str;
        default = "https://api.github.com";
        description = "HTTPS GitHub API base URL.";
      };
      privateKeyFile = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = "Absolute path outside the Nix store to a root-owned 0400 GitHub App private key delivered with LoadCredential.";
      };
      privateKeyEncryptedFile = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = "Absolute path outside the Nix store to an encrypted GitHub App private key delivered with LoadCredentialEncrypted.";
      };
      databasePath = lib.mkOption {
        type = lib.types.str;
        default = "/var/lib/inner-loop-github-broker/broker.db";
        description = "Broker-owned SQLite database for bindings, publications, and approvals.";
      };
      socketDirectory = lib.mkOption {
        type = lib.types.str;
        default = "/run/inner-loop-github-broker";
        description = "Directory containing the request and operator sockets. The broker UID owns it and the broker group can access it.";
      };
      user = lib.mkOption {
        type = lib.types.str;
        default = "inner-loop-github-broker";
        description = "Dedicated system user for the GitHub App broker.";
      };
      group = lib.mkOption {
        type = lib.types.str;
        default = "inner-loop-github-broker";
        description = "Dedicated group for the GitHub App broker and API socket access.";
      };
      operatorUser = lib.mkOption {
        type = lib.types.str;
        default = "root";
        description = "System user allowed to connect to the operator socket and run inner-loop-github-operator.";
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
        default = "/run/inner-loop/helper.sock";
        description = "Unix socket used by the API to reach the root container helper.";
      };
      rootfs = lib.mkOption {
        type = lib.types.nullOr lib.types.path;
        default = null;
        description = "Prepared nspawn root filesystem. Required when the helper is enabled.";
      };
      workspaceRoot = lib.mkOption {
        type = lib.types.path;
        default = "/var/lib/inner-loop-helper";
        description = "Root-owned parent for task workspaces created by the helper. The API user must not be able to replace it.";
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
        assertion = cfg.runner == "local" || cfg.containerHelper.enable;
        message = "The nspawn runner requires services.inner-loop.containerHelper.enable.";
      }
      {
        assertion = loopbackHost || cfg.allowedHosts != [ ];
        message = "A non-loopback API address requires services.inner-loop.allowedHosts.";
      }
      {
        assertion = !cfg.mcp.enable || cfg.mcp.package != null;
        message = "services.inner-loop.mcp.package is required when the MCP adapter is enabled.";
      }
      {
        assertion =
          !cfg.mcp.enable
          || loopbackMcpHost
          || (
            cfg.mcp.allowedHosts != [ ]
            && builtins.all (host: lib.trim host != "" && !(lib.hasInfix "," host)) cfg.mcp.allowedHosts
          );
        message = "A non-loopback services.inner-loop.mcp.address requires services.inner-loop.mcp.allowedHosts.";
      }
      {
        assertion = !cfg.containerHelper.enable || cfg.containerHelper.rootfs != null;
        message = "services.inner-loop.containerHelper.rootfs is required when the helper is enabled.";
      }
      {
        assertion =
          builtins.all
            (id: validRepositoryId id && validRepositoryUrl cfg.writeRepositories.${id})
            (lib.attrNames cfg.writeRepositories);
        message = "services.inner-loop.writeRepositories keys must match [A-Za-z0-9._-]+ (not . or ..) and values must be HTTPS URLs without userinfo.";
      }
      {
        assertion = !cfg.containerHelper.enable || lib.hasPrefix "/" cfg.piPath;
        message = "services.inner-loop.piPath must be absolute when the container helper is enabled.";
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
        message = "services.inner-loop.containerHelper.workspaceRoot must not be equal to or under a user-writable directory.";
      }
      {
        assertion =
          !cfg.containerHelper.enable
          || (
            builtins.dirOf cfg.containerHelper.socketPath == "/run/inner-loop"
            && builtins.baseNameOf cfg.containerHelper.socketPath != ""
            && builtins.baseNameOf cfg.containerHelper.socketPath != "."
            && builtins.baseNameOf cfg.containerHelper.socketPath != ".."
          );
        message = "services.inner-loop.containerHelper.socketPath must name one file directly under /run/inner-loop.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || cfg.githubBroker.mode != "github-app"
          || cfg.githubBroker.appId != null;
        message = "services.inner-loop.githubBroker.appId is required when the GitHub App broker mode is enabled.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || cfg.githubBroker.mode != "public-read-only"
          || (
            cfg.githubBroker.appId == null
            && cfg.githubBroker.allowedInstallations == [ ]
            && cfg.githubBroker.privateKeyFile == null
            && cfg.githubBroker.privateKeyEncryptedFile == null
            && cfg.githubBroker.gatewayUrl == ""
            && cfg.githubBroker.gatewayCaFile == ""
            && cfg.githubBroker.gatewayClientCertificateFile == ""
            && cfg.githubBroker.gatewayClientKeyFile == ""
            && cfg.githubBroker.gatewayPublicationRepositoryIds == [ ]
          );
        message = "services.inner-loop.githubBroker public-read-only mode must not set App or gateway publication settings.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || cfg.githubBroker.mode != "github-app"
          || (cfg.githubBroker.privateKeyFile != null) != (cfg.githubBroker.privateKeyEncryptedFile != null);
        message = "services.inner-loop.githubBroker GitHub App mode requires exactly one of privateKeyFile or privateKeyEncryptedFile.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || (
            let
              validKeyPath = value:
                value != null
                && lib.hasPrefix "/" value
                && !lib.hasPrefix "/nix/store/" value;
            in
            cfg.githubBroker.mode != "github-app"
            || validKeyPath cfg.githubBroker.privateKeyFile
            || validKeyPath cfg.githubBroker.privateKeyEncryptedFile
          );
        message = "services.inner-loop.githubBroker private key source must be an absolute path outside the Nix store.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || (
            cfg.githubBroker.mode != "github-app"
            || (
              cfg.githubBroker.allowedInstallations != [ ]
              && builtins.all
                (entry:
                  entry.installationId > 0
                  && entry.accountId > 0
                  && lib.trim entry.accountLogin != "")
                cfg.githubBroker.allowedInstallations
            )
          );
        message = "services.inner-loop.githubBroker.allowedInstallations must contain at least one valid installation in GitHub App mode.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || (
            lib.hasPrefix "https://" cfg.githubBroker.apiBaseUrl
            && !(lib.hasInfix "@" cfg.githubBroker.apiBaseUrl)
            && !(lib.hasInfix "?" cfg.githubBroker.apiBaseUrl)
            && !(lib.hasInfix "#" cfg.githubBroker.apiBaseUrl)
            && !(lib.hasInfix " " cfg.githubBroker.apiBaseUrl)
          );
        message = "services.inner-loop.githubBroker.apiBaseUrl must be an HTTPS origin without userinfo, query, fragment, or spaces.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || (
            cfg.githubBroker.user != cfg.user
            && (cfg.githubBroker.mode == "public-read-only" || (cfg.githubBroker.operatorUser != cfg.user && cfg.githubBroker.user != cfg.githubBroker.operatorUser))
          );
        message = "services.inner-loop.githubBroker user, operatorUser (when operator socket is enabled), and API user must be distinct.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || (
            lib.hasPrefix "/" cfg.githubBroker.databasePath
            && lib.hasPrefix "/" cfg.githubBroker.socketDirectory
            && lib.hasPrefix "/run/" cfg.githubBroker.socketDirectory
          );
        message = "services.inner-loop.githubBroker.databasePath and socketDirectory must be absolute and socketDirectory must be under /run.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || cfg.githubBroker.mode != "gateway-publication"
          || (
            cfg.githubBroker.appId == null
            && cfg.githubBroker.allowedInstallations == [ ]
            && cfg.githubBroker.privateKeyFile == null
            && cfg.githubBroker.privateKeyEncryptedFile == null
            && cfg.githubBroker.gatewayUrl != ""
            && cfg.githubBroker.gatewayCaFile != ""
            && cfg.githubBroker.gatewayClientCertificateFile != ""
            && cfg.githubBroker.gatewayClientKeyFile != ""
            && cfg.githubBroker.gatewayPublicationRepositoryIds != [ ]
          );
        message = "services.inner-loop.githubBroker gateway-publication mode requires gateway settings/publication repository IDs and must not set local App credentials.";
      }
      {
        assertion =
          !cfg.githubBroker.enable
          || cfg.githubBroker.mode != "gateway-publication"
          || (
            lib.hasPrefix "https://" cfg.githubBroker.gatewayUrl
            && !(lib.hasSuffix "/" cfg.githubBroker.gatewayUrl)
            && !(lib.hasInfix "@" cfg.githubBroker.gatewayUrl)
            && !(lib.hasInfix "?" cfg.githubBroker.gatewayUrl)
            && !(lib.hasInfix "#" cfg.githubBroker.gatewayUrl)
            && !(lib.hasInfix " " cfg.githubBroker.gatewayUrl)
            && !(lib.hasInfix "\t" cfg.githubBroker.gatewayUrl)
          );
        message = "services.inner-loop.githubBroker.gatewayUrl must be an HTTPS origin without userinfo, query, fragment, trailing slash, or spaces.";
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
        message = "services.inner-loop.githubBroker gateway certificate paths must be absolute runtime paths outside the Nix store.";
      }
      {
        assertion = !(cfg.githubBroker.enable && cfg.githubGateway.enable);
        message = "services.inner-loop.githubBroker and githubGateway are mutually exclusive; the gateway mode must not run the local broker.";
      }
      {
        assertion =
          !cfg.githubGateway.enable
          || (
            lib.hasPrefix "https://" cfg.githubGateway.url
            && !(lib.hasSuffix "/" cfg.githubGateway.url)
            && !(lib.hasInfix "@" cfg.githubGateway.url)
            && !(lib.hasInfix "?" cfg.githubGateway.url)
            && !(lib.hasInfix "#" cfg.githubGateway.url)
            && !(lib.hasInfix " " cfg.githubGateway.url)
            && !(lib.hasInfix "\t" cfg.githubGateway.url)
          );
        message = "services.inner-loop.githubGateway.url must be an HTTPS origin without userinfo, query, fragment, trailing slash, or spaces.";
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
        message = "services.inner-loop.githubGateway certificate paths must be absolute runtime paths outside the Nix store.";
      }
    ];

    warnings =
      lib.optional (cfg.runner == "local" && (cfg.cpu != 2 || cfg.memory != 4096))
        "services.inner-loop.cpu and .memory are ignored by the local runner; they apply to the nspawn backend.";

    users.groups.${cfg.group} = { };
    users.users.${cfg.user} = {
      isSystemUser = true;
      group = cfg.group;
      home = cfg.home;
      createHome = false;
      extraGroups = lib.optional cfg.githubBroker.enable cfg.githubBroker.group;
    };
    users.groups.${cfg.githubBroker.group} = lib.mkIf cfg.githubBroker.enable { };
    users.users.${cfg.githubBroker.user} = lib.mkIf cfg.githubBroker.enable {
      isSystemUser = true;
      group = cfg.githubBroker.group;
      home = "/var/lib/inner-loop-github-broker";
      createHome = false;
    };

    systemd.tmpfiles.rules = [
      (if cfg.githubBroker.enable then "d ${cfg.home} 0710 ${cfg.user} ${cfg.githubBroker.group} -" else "d ${cfg.home} 0700 ${cfg.user} ${cfg.group} -")
      (if cfg.githubBroker.enable then "d ${cfg.workspaceRoot} 2770 ${cfg.user} ${cfg.githubBroker.group} -" else "d ${cfg.workspaceRoot} 0750 ${cfg.user} ${cfg.group} -")
      "d ${cfg.logRoot} 0750 ${cfg.user} ${cfg.group} -"
    ]
    ++ lib.optional cfg.containerHelper.enable "d /run/inner-loop 0750 root ${cfg.group} -"
    ++ lib.optional cfg.containerHelper.enable "d ${cfg.containerHelper.workspaceRoot} 0700 root root -"
    ++ lib.optionals cfg.githubBroker.enable [
      "z ${cfg.home} 0710 ${cfg.user} ${cfg.githubBroker.group} -"
      "z ${cfg.workspaceRoot} 2770 ${cfg.user} ${cfg.githubBroker.group} -"
    ]
    ++ lib.optional cfg.githubBroker.enable "d /var/lib/inner-loop-github-broker 0700 ${cfg.githubBroker.user} ${cfg.githubBroker.group} -"
    ++ lib.optional cfg.githubBroker.enable "d /var/lib/inner-loop-github-broker/state 0700 ${cfg.githubBroker.user} ${cfg.githubBroker.group} -"
    ++ lib.optional cfg.githubBroker.enable "d ${cfg.githubBroker.socketDirectory} 0750 ${cfg.githubBroker.user} ${cfg.githubBroker.group} -"
    ++ lib.optional cfg.githubBroker.enable "d ${builtins.dirOf cfg.githubBroker.databasePath} 0700 ${cfg.githubBroker.user} ${cfg.githubBroker.group} -";

    systemd.sockets.inner-loop-container-helper = lib.mkIf cfg.containerHelper.enable {
      description = "inner-loop container helper socket";
      wantedBy = [ "sockets.target" ];
      listenStreams = [ cfg.containerHelper.socketPath ];
      socketConfig = {
        SocketMode = "0660";
        SocketUser = "root";
        SocketGroup = cfg.group;
        RemoveOnStop = true;
      };
    };

    systemd.services.inner-loop-container-helper = lib.mkIf cfg.containerHelper.enable {
      description = "inner-loop root container helper";
      after = [ "systemd-tmpfiles-setup.service" ];
      serviceConfig = {
        ExecStart = pkgs.writeShellScript "inner-loop-container-helper" ''
          set -euo pipefail
          uid="$(${pkgs.coreutils}/bin/id -u -- ${lib.escapeShellArg cfg.user})"
          gid="$(${pkgs.getent}/bin/getent group ${lib.escapeShellArg cfg.group} | ${pkgs.coreutils}/bin/cut -d: -f3)"
          case "$uid" in
            ""|*[!0-9]*) echo "cannot resolve helper user" >&2; exit 1 ;;
          esac
          case "$gid" in
            ""|*[!0-9]*) echo "cannot resolve helper group" >&2; exit 1 ;;
          esac
          export INNER_LOOP_HELPER_UID="$uid" INNER_LOOP_HELPER_GID="$gid"
          exec ${cfg.package}/bin/inner-loop-container-helper
        '';
        User = "root";
        Group = "root";
        Restart = "on-failure";
        KillMode = "process";
      };
      environment = {
        INNER_LOOP_HELPER_SOCKET = cfg.containerHelper.socketPath;
        INNER_LOOP_HELPER_LISTEN_FD = "3";
        INNER_LOOP_HELPER_RECORDER = "${cfg.package}/bin/inner-loop-container-helper";
        INNER_LOOP_HELPER_WORKSPACE_ROOT = cfg.containerHelper.workspaceRoot;
        INNER_LOOP_HELPER_ROOTFS = toString cfg.containerHelper.rootfs;
        INNER_LOOP_HELPER_PI = cfg.piPath;
        INNER_LOOP_HELPER_MODEL = cfg.model;
        INNER_LOOP_HELPER_STORE = cfg.containerHelper.store;
        INNER_LOOP_HELPER_TIMEOUT_SECONDS = toString cfg.containerHelper.timeoutSeconds;
      };
    };

    systemd.services.inner-loop-mcp = lib.mkIf cfg.mcp.enable {
      description = "inner-loop MCP adapter";
      wantedBy = [ "multi-user.target" ];
      after = [ "inner-loop.service" ];
      wants = [ "inner-loop.service" ];
      serviceConfig = {
        ExecStart = "${cfg.mcp.package}/bin/inner-loop-mcp-adapter";
        User = cfg.user;
        Group = cfg.group;
        Restart = "on-failure";
        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
      };
      environment = {
        INNER_LOOP_API_URL = cfg.mcp.apiUrl;
        INNER_LOOP_CLIENT_LABEL = cfg.mcp.clientLabel;
        INNER_LOOP_MCP_HOST = cfg.mcp.address;
        INNER_LOOP_MCP_ALLOWED_HOSTS = lib.concatStringsSep "," cfg.mcp.allowedHosts;
        INNER_LOOP_MCP_PORT = toString cfg.mcp.port;
        INNER_LOOP_API_TIMEOUT_MS = toString cfg.mcp.apiTimeoutMs;
        INNER_LOOP_START_TIMEOUT_MS = toString cfg.mcp.startTimeoutMs;
        INNER_LOOP_MCP_SESSION_TTL_MS = toString cfg.mcp.sessionTtlMs;
        INNER_LOOP_MCP_MAX_SESSIONS = toString cfg.mcp.maxSessions;
      };
    };

    systemd.services.inner-loop-github-broker = lib.mkIf cfg.githubBroker.enable {
      description = "inner-loop GitHub repository broker";
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" "systemd-tmpfiles-setup.service" ];
      serviceConfig = {
        ExecStart = pkgs.writeShellScript "inner-loop-github-broker" ''
          set -euo pipefail
          request_uid="$(${pkgs.coreutils}/bin/id -u -- ${lib.escapeShellArg cfg.user})"
          case "$request_uid" in
            ""|*[!0-9]*) echo "cannot resolve inner-loop API user" >&2; exit 1 ;;
          esac
          export INNER_LOOP_GITHUB_REQUEST_UID="$request_uid"
          ${lib.optionalString (cfg.githubBroker.mode != "public-read-only") ''
            operator_uid="$(${pkgs.coreutils}/bin/id -u -- ${lib.escapeShellArg cfg.githubBroker.operatorUser})"
            case "$operator_uid" in
              ""|*[!0-9]*) echo "cannot resolve GitHub broker operator user" >&2; exit 1 ;;
            esac
            export INNER_LOOP_GITHUB_OPERATOR_UID="$operator_uid"
          ''}
          exec ${cfg.package}/bin/inner-loop-github-broker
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
          (builtins.dirOf cfg.githubBroker.databasePath)
          cfg.workspaceRoot
        ];
        LoadCredential = lib.optional (cfg.githubBroker.privateKeyFile != null) "github-app.pem:${cfg.githubBroker.privateKeyFile}";
        LoadCredentialEncrypted = lib.optional (cfg.githubBroker.privateKeyEncryptedFile != null) "github-app.pem:${cfg.githubBroker.privateKeyEncryptedFile}";
      };
      path = [
        pkgs.coreutils
        pkgs.bash
        pkgs.curl
        pkgs.openssl
        pkgs.git
      ];
      environment = {
        INNER_LOOP_GITHUB_BROKER_MODE = cfg.githubBroker.mode;
        INNER_LOOP_GITHUB_BROKER_DB = cfg.githubBroker.databasePath;
        INNER_LOOP_GITHUB_REQUEST_SOCKET = "${cfg.githubBroker.socketDirectory}/request.sock";
        INNER_LOOP_GITHUB_API_BASE_URL = cfg.githubBroker.apiBaseUrl;
        INNER_LOOP_GITHUB_CHECKOUT_ROOT = cfg.workspaceRoot;
        INNER_LOOP_GITHUB_STATE_ROOT = "/var/lib/inner-loop-github-broker/state";
        INNER_LOOP_GITHUB_CURL = "${pkgs.curl}/bin/curl";
        INNER_LOOP_GITHUB_OPENSSL = "${pkgs.openssl}/bin/openssl";
      } // lib.optionalAttrs (cfg.githubBroker.mode != "public-read-only") {
        INNER_LOOP_GITHUB_OPERATOR_SOCKET = "${cfg.githubBroker.socketDirectory}/operator.sock";
      } // lib.optionalAttrs (cfg.githubBroker.mode == "github-app") {
        INNER_LOOP_GITHUB_APP_ID = toString (if cfg.githubBroker.appId == null then 0 else cfg.githubBroker.appId);
        INNER_LOOP_GITHUB_ALLOWED_INSTALLATIONS = builtins.toJSON (map (entry: {
          installation_id = entry.installationId;
          account_id = entry.accountId;
          account_login = entry.accountLogin;
        }) cfg.githubBroker.allowedInstallations);
      } // lib.optionalAttrs (cfg.githubBroker.mode == "gateway-publication") {
        INNER_LOOP_GITHUB_GATEWAY_URL = cfg.githubBroker.gatewayUrl;
        INNER_LOOP_GITHUB_GATEWAY_CA_FILE = cfg.githubBroker.gatewayCaFile;
        INNER_LOOP_GITHUB_GATEWAY_CLIENT_CERT_FILE = cfg.githubBroker.gatewayClientCertificateFile;
        INNER_LOOP_GITHUB_GATEWAY_CLIENT_KEY_FILE = cfg.githubBroker.gatewayClientKeyFile;
        INNER_LOOP_GITHUB_GATEWAY_CURL = "${pkgs.curl}/bin/curl";
        INNER_LOOP_GITHUB_GATEWAY_GIT = "${pkgs.git}/bin/git";
        INNER_LOOP_GITHUB_GATEWAY_PUBLICATION_REPOSITORY_IDS = builtins.toJSON cfg.githubBroker.gatewayPublicationRepositoryIds;
      };
    };

    systemd.services.inner-loop = {
      description = "inner-loop task API";
      wantedBy = [ "multi-user.target" ];
      after = [ "network.target" ] ++ lib.optional cfg.containerHelper.enable "inner-loop-container-helper.socket" ++ lib.optional cfg.githubBroker.enable "inner-loop-github-broker.service";
      requires = lib.optional cfg.containerHelper.enable "inner-loop-container-helper.socket";
      wants = lib.optional cfg.githubBroker.enable "inner-loop-github-broker.service";
      serviceConfig = {
        ExecStart = "${cfg.package}/bin/inner-loop-server";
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
        INNER_LOOP_HOST = cfg.address;
        INNER_LOOP_PORT = toString cfg.port;
        HOME = cfg.home;
        INNER_LOOP_WORKSPACE = cfg.workspaceRoot;
        INNER_LOOP_LOG_ROOT = cfg.logRoot;
        INNER_LOOP_PI_PATH = cfg.piPath;
        INNER_LOOP_MODEL = cfg.model;
        INNER_LOOP_MAX_CONCURRENCY = toString cfg.max_concurrency;
        INNER_LOOP_TIMEOUT_SECONDS = toString cfg.timeout;
        INNER_LOOP_ALLOWED_HOSTS = lib.concatStringsSep "," cfg.allowedHosts;
        INNER_LOOP_WRITE_REPOSITORIES = builtins.toJSON cfg.writeRepositories;
        INNER_LOOP_REPOSITORY_CLONE = if cfg.runner == "local" then "1" else "0";
      }
      // lib.optionalAttrs (cfg.runner == "nspawn" && cfg.containerHelper.enable) {
        INNER_LOOP_HELPER_SOCKET = cfg.containerHelper.socketPath;
      }
      // lib.optionalAttrs (cfg.databasePath != null) {
        INNER_LOOP_DATABASE = cfg.databasePath;
      }
      // lib.optionalAttrs (cfg.agentGhOpRef != null) {
        AGENT_GH_OP_REF = cfg.agentGhOpRef;
      }
      // lib.optionalAttrs cfg.githubBroker.enable {
        INNER_LOOP_GITHUB_REQUEST_SOCKET = "${cfg.githubBroker.socketDirectory}/request.sock";
        INNER_LOOP_GITHUB_LEASE_SECONDS = "60";
      }
      // lib.optionalAttrs cfg.githubGateway.enable {
        INNER_LOOP_GITHUB_GATEWAY_URL = cfg.githubGateway.url;
        INNER_LOOP_GITHUB_GATEWAY_CA_FILE = cfg.githubGateway.caFile;
        INNER_LOOP_GITHUB_GATEWAY_CLIENT_CERT_FILE = cfg.githubGateway.clientCertificateFile;
        INNER_LOOP_GITHUB_GATEWAY_CLIENT_KEY_FILE = cfg.githubGateway.clientKeyFile;
        INNER_LOOP_GITHUB_GATEWAY_CURL = "${pkgs.curl}/bin/curl";
        INNER_LOOP_GITHUB_GATEWAY_GIT = "${pkgs.git}/bin/git";
      };
    };
  };
}
