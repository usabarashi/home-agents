{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.home-agents;
  databaseDirectory = if cfg.databasePath == null then null else builtins.dirOf cfg.databasePath;
  piSettingsFile =
    if cfg.piSettings == null then
      null
    else
      pkgs.writeText "home-agents-pi-settings.json" (builtins.toJSON cfg.piSettings);
  agentsMdFile =
    if cfg.agentsMd == null then null else pkgs.writeText "home-agents-AGENTS.md" cfg.agentsMd;
  attachmentRoot =
    if cfg.attachments.root == null then
      "${cfg.logRoot}/attachments"
    else
      toString cfg.attachments.root;
  installAgentFiles = pkgs.writeShellScript "home-agents-install-agent-files" (
    ''
      set -eu
      ${pkgs.coreutils}/bin/install -d -m 0700 ${lib.escapeShellArg "${cfg.home}/.pi"} ${lib.escapeShellArg "${cfg.home}/.pi/agent"}
    ''
    + lib.optionalString (cfg.piSettings != null) ''
      ${pkgs.coreutils}/bin/install -m 0600 ${lib.escapeShellArg (toString piSettingsFile)} ${lib.escapeShellArg "${cfg.home}/.pi/agent/settings.json"}
    ''
    + lib.optionalString (cfg.agentsMd != null) ''
      ${pkgs.coreutils}/bin/install -m 0600 ${lib.escapeShellArg (toString agentsMdFile)} ${lib.escapeShellArg "${cfg.home}/.pi/agent/AGENTS.md"}
    ''
  );
  pathParts =
    value: builtins.filter (part: part != "" && part != ".") (lib.splitString "/" (toString value));
  normalizePath = value: "/" + lib.concatStringsSep "/" (pathParts value);
  hasUnsafeUrlChar =
    value:
    builtins.any (char: lib.hasInfix char value) [
      " "
      "\t"
      "\n"
      "\r"
      "\\"
    ];
  validHttpsOrigin =
    value:
    builtins.match "https://[^/?#@[:space:][:cntrl:]]+" value != null && !(hasUnsafeUrlChar value);
  validHttpsOriginAllowTrailingSlash =
    value:
    validHttpsOrigin value
    || (lib.hasSuffix "/" value && validHttpsOrigin (lib.removeSuffix "/" value));
  validHttpsUrl =
    value:
    builtins.match "https://[^/?#@[:space:][:cntrl:]]+([/?][^#[:space:][:cntrl:]]*)?" value != null
    && !(hasUnsafeUrlChar value);
  loopbackUrlAuthority = "(${
    lib.concatStringsSep "|" (
      map lib.escapeRegex [
        "127.0.0.1"
        "localhost"
        "::1"
        "[::1]"
      ]
    )
  })(:[0-9]+)?";
  validMcpApiUrl =
    value: validHttpsOrigin value || builtins.match "http://${loopbackUrlAuthority}" value != null;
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
  validRepositoryUrl =
    url:
    let
      matched = builtins.match "https://([^:/?#[:space:]]+)(:[0-9]+)?([/?#][^[:space:]]*)?" url;
      authority = if matched == null then null else builtins.head matched;
      portGroup = if matched == null then null else builtins.elemAt matched 1;
      port =
        if portGroup == null then
          443
        else
          builtins.fromJSON (builtins.substring 1 (builtins.stringLength portGroup - 1) portGroup);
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
    (lib.mkRenamedOptionModule
      [ "services" "home-agents" "max_concurrency" ]
      [ "services" "home-agents" "maxConcurrency" ]
    )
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
      description = "Address for the Web API. The API does not authenticate requests: network reachability grants full task execution, reading, cancellation, and publication/merge-request authority. Host allowlisting only mitigates DNS rebinding and is not authentication; a non-loopback binding requires allowedHosts and accepts unauthenticated task submission.";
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

    attachments = {
      enable = lib.mkEnableOption "image attachment uploads and image input support (default: false)";
      imageModels = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        description = "Effective Pi model IDs allowed to receive image attachments (for example \"opencode-go/deepseek-v4.1-flash\"); use \"*\" to allow every model. Defaults to an empty list, which rejects image-bearing requests with attachments_model_unsupported. The effective model is the task model override when present, otherwise services.home-agents.model. When attachments are disabled, image uploads are rejected with attachments_unavailable.";
      };
      root = lib.mkOption {
        type = lib.types.nullOr lib.types.externalPath;
        default = null;
        description = "Storage root for API canonical attachment copies. When null, defaults to <logRoot>/attachments. Must be an absolute host path outside the Nix store; the helper attachment source root uses the same path. A custom path is created with mode 0700 and added to the service ReadWritePaths. Cleanup commands must set HOME_AGENTS_ATTACHMENT_ROOT to the same path so retention deletion removes canonical copies.";
      };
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

    piSettings = lib.mkOption {
      type = lib.types.nullOr (lib.types.attrsOf lib.types.json);
      default = null;
      example = {
        defaultTools = [ "+codemode" ];
        defaultProjectTrust = "never";
      };
      description = "Pi Coding Agent settings.json contents as a JSON-compatible attribute set. When set, the module writes it to <home>/.pi/agent/settings.json for the local runner and passes it to nspawn tasks through a per-container writable agent directory. The serialized JSON is stored in the Nix store, so do not include credentials; provision Pi authentication separately.";
    };

    agentsMd = lib.mkOption {
      type = lib.types.nullOr lib.types.str;
      default = null;
      example = ''
        Run the verification commands before proposing changes.
      '';
      description = "Pi global AGENTS.md instructions. When set, the module writes the content to <home>/.pi/agent/AGENTS.md for the local runner. For nspawn tasks it appends the content to Pi's system prompt without replacing the container's default agent directory; when piSettings is also set, both files are copied into the per-container writable agent directory selected with PI_CODING_AGENT_DIR. The content is stored in the Nix store, so do not include credentials. Setting it to null leaves any previously written local AGENTS.md in place.";
    };

    maxConcurrency = lib.mkOption {
      type = lib.types.ints.between 1 64;
      default = 2;
      description = "Maximum number of concurrently running tasks.";
    };

    cpu = lib.mkOption {
      type = lib.types.ints.between 1 65536;
      default = 2;
      description = "CPU quota applied to each nspawn task unit; ignored by the local runner.";
    };

    memory = lib.mkOption {
      type = lib.types.ints.between 1 1048576;
      default = 4096;
      description = "Memory limit in MiB applied to each nspawn task unit; ignored by the local runner.";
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
      description = "Execution backend. The nspawn backend requires services.home-agents.containerHelper.enable and cannot be used without it. The local runner executes Pi and task commands as services.home-agents.user (the same UID as the API), so every process running as that user shares one trust boundary and can read or modify the API home, Pi authentication, metadata database, logs, and all task workspaces, and can reach the loopback API. Use the local runner only with trusted repositories. The local runner cannot be combined with services.home-agents.containerHelper.enable.";
    };

    user = lib.mkOption {
      type = lib.types.str;
      default = "home-agents";
      description = "Dedicated system user for the API and local-runner Pi/task processes. With the local runner, those task processes run as this user and are inside the same trust boundary as the API. The MCP adapter runs under a separate dynamic user.";
    };

    group = lib.mkOption {
      type = lib.types.str;
      default = "home-agents";
      description = "Group for the dedicated system user.";
    };

    allowedHosts = lib.mkOption {
      type = lib.types.listOf lib.types.str;
      default = [ ];
      description = "Additional host:port values for the HTTP Host allowlist. Host allowlisting is only DNS rebinding protection, not authentication. Loopback Host headers are accepted automatically only for loopback binds; non-loopback binds must list every accepted Host value.";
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
        description = "Address for the MCP adapter. The adapter does not authenticate requests unless accessTeamDomain and accessAudience enable Cloudflare Access JWT verification; otherwise network reachability grants authority over every MCP tool, including task submission/execution, reading, publication, and merge/update requests. A non-loopback binding also requires allowedHosts for DNS rebinding protection.";
      };
      port = lib.mkOption {
        type = lib.types.port;
        default = 8090;
        description = "TCP port for the MCP adapter.";
      };
      allowedHosts = lib.mkOption {
        type = lib.types.listOf lib.types.str;
        default = [ ];
        description = "Allowed Host header values for DNS rebinding protection when the MCP adapter listens on a non-loopback address. Host allowlisting is not authentication; enable accessTeamDomain/accessAudience or enforce network restrictions.";
      };
      apiUrl = lib.mkOption {
        type = lib.types.str;
        default = "http://127.0.0.1:${toString cfg.port}";
        description = "HTTP API base URL used by the MCP adapter.";
      };
      clientLabel = lib.mkOption {
        type = lib.types.str;
        default = "mcp-adapter";
        description = "Self-declared client label sent to the HTTP API. It is not authentication and any reachable client can choose any label.";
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
      accessTeamDomain = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = "Optional Cloudflare Access team domain (HTTPS origin such as https://team.cloudflareaccess.com) for verifying Cf-Access-Jwt-Assertion on /mcp. Must be set together with accessAudience. Default null leaves the MCP adapter unauthenticated; network reachability then grants full tool authority.";
      };
      accessAudience = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = "Optional Cloudflare Access application audience (AUD) tag required when accessTeamDomain is set. Default null leaves the MCP adapter unauthenticated.";
      };
      accessCertsUrl = lib.mkOption {
        type = lib.types.nullOr lib.types.str;
        default = null;
        description = "Optional HTTPS URL for the Cloudflare Access JWKS certificates endpoint. Defaults to <accessTeamDomain>/cdn-cgi/access/certs when accessTeamDomain is set.";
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
        assertion = !(cfg.runner == "local" && cfg.containerHelper.enable);
        message = "services.home-agents.runner = \"local\" cannot be combined with services.home-agents.containerHelper.enable: local-runner task processes share the API UID and could reach the root container helper socket. Use runner = \"nspawn\" or disable the container helper.";
      }
      {
        assertion =
          cfg.attachments.root == null
          || (
            let
              value = toString cfg.attachments.root;
            in
            lib.hasPrefix "/" value
            && !(builtins.any (part: part == "..") (lib.splitString "/" value))
            && value != builtins.storeDir
            && !(lib.hasPrefix "${builtins.storeDir}/" value)
          );
        message = "services.home-agents.attachments.root must be an absolute path outside the Nix store without .. components.";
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
        assertion =
          !cfg.mcp.enable
          || builtins.all (host: lib.trim host != "" && !(lib.hasInfix "," host)) cfg.mcp.allowedHosts;
        message = "services.home-agents.mcp.allowedHosts entries must be non-empty and must not contain commas.";
      }
      {
        assertion =
          !cfg.mcp.enable || (cfg.mcp.accessTeamDomain == null) == (cfg.mcp.accessAudience == null);
        message = "services.home-agents.mcp.accessTeamDomain and services.home-agents.mcp.accessAudience must be set together.";
      }
      {
        assertion = !cfg.mcp.enable || cfg.mcp.accessCertsUrl == null || cfg.mcp.accessTeamDomain != null;
        message = "services.home-agents.mcp.accessCertsUrl requires services.home-agents.mcp.accessTeamDomain and services.home-agents.mcp.accessAudience.";
      }
      {
        assertion =
          !cfg.mcp.enable
          || cfg.mcp.accessTeamDomain == null
          || validHttpsOriginAllowTrailingSlash cfg.mcp.accessTeamDomain;
        message = "services.home-agents.mcp.accessTeamDomain must be an HTTPS origin without a path, userinfo, query, fragment, or whitespace.";
      }
      {
        assertion =
          !cfg.mcp.enable || cfg.mcp.accessCertsUrl == null || validHttpsUrl cfg.mcp.accessCertsUrl;
        message = "services.home-agents.mcp.accessCertsUrl must be an HTTPS URL without userinfo, fragment, or whitespace.";
      }
      {
        assertion =
          !cfg.mcp.enable
          || cfg.mcp.accessAudience == null
          || (
            lib.trim cfg.mcp.accessAudience != ""
            && builtins.match "[^[:cntrl:]]+" cfg.mcp.accessAudience != null
          );
        message = "services.home-agents.mcp.accessAudience must be non-empty and must not contain control characters.";
      }
      {
        assertion = !cfg.containerHelper.enable || cfg.containerHelper.rootfs != null;
        message = "services.home-agents.containerHelper.rootfs is required when the helper is enabled.";
      }
      {
        assertion =
          !cfg.containerHelper.enable
          || (
            let
              userUid = config.users.users.${cfg.user}.uid;
              groupGid = config.users.groups.${cfg.group}.gid;
              userSafe =
                if userUid == null then
                  config.users.users.${cfg.user}.isSystemUser
                else
                  userUid != 1000 && userUid != 0;
              groupSafe = groupGid == null || (groupGid != 1000 && groupGid != 0);
            in
            userSafe && groupSafe
          );
        message = "services.home-agents.user and group must not use UID/GID 0 or 1000 (the container task UID) when the container helper is enabled.";
      }
      {
        assertion = builtins.all (
          id: validRepositoryId id && validRepositoryUrl cfg.writeRepositories.${id}
        ) (lib.attrNames cfg.writeRepositories);
        message = "services.home-agents.writeRepositories keys must match [A-Za-z0-9._-]+ (not . or ..) and values must be HTTPS URLs without userinfo.";
      }
      {
        assertion = !cfg.containerHelper.enable || lib.hasPrefix "/" cfg.piPath;
        message = "services.home-agents.piPath must be absolute when the container helper is enabled.";
      }
      {
        assertion =
          !(
            cfg.runner == "nspawn"
            && cfg.containerHelper.enable
            && (cfg.piSettings != null || cfg.agentsMd != null)
          )
          || cfg.containerHelper.store == "/nix/store";
        message = "services.home-agents.containerHelper.store must be /nix/store when piSettings or agentsMd is used with the nspawn runner.";
      }
      {
        assertion = !cfg.containerHelper.enable || normalizePath cfg.containerHelper.workspaceRoot != "/";
        message = "services.home-agents.containerHelper.workspaceRoot must not be /.";
      }
      {
        assertion =
          !cfg.containerHelper.enable
          || (
            let
              parts =
                value: builtins.filter (part: part != "" && part != ".") (lib.splitString "/" (toString value));
              normalize = value: "/" + lib.concatStringsSep "/" (parts value);
              isNormal =
                value: lib.hasPrefix "/" (toString value) && !(builtins.any (part: part == "..") (parts value));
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
            && builtins.all (
              userPath: path != userPath && userPath != "/" && !lib.hasPrefix "${userPath}/" path
            ) userPaths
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

    ];

    warnings =
      lib.optional (cfg.runner == "local" && (cfg.cpu != 2 || cfg.memory != 4096))
        "services.home-agents.cpu and .memory are ignored by the local runner; they apply to the nspawn backend.";

    users.groups = lib.mkMerge [
      (lib.mkIf (cfg.group != "root") { ${cfg.group} = { }; })
    ];
    users.users = lib.mkMerge [
      (lib.mkIf (cfg.user != "root") {
        ${cfg.user} = {
          isSystemUser = true;
          group = cfg.group;
          home = cfg.home;
          createHome = false;
        };
      })
    ];

    systemd.tmpfiles.rules = [
      "d ${cfg.home} 0700 ${cfg.user} ${cfg.group} -"
      "d ${cfg.workspaceRoot} 0750 ${cfg.user} ${cfg.group} -"
      "d ${cfg.logRoot} 0750 ${cfg.user} ${cfg.group} -"
    ]
    ++ lib.optional (cfg.attachments.root != null) "d ${attachmentRoot} 0700 ${cfg.user} ${cfg.group} -"
    ++ lib.optional cfg.containerHelper.enable "d /run/home-agents 0750 root ${cfg.group} -"
    ++ lib.optional cfg.containerHelper.enable "d ${cfg.containerHelper.workspaceRoot} 0700 root root -";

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
        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectKernelTunables = true;
        ProtectKernelModules = true;
        ProtectControlGroups = true;
        RestrictAddressFamilies = [
          "AF_UNIX"
          "AF_NETLINK"
        ];
        CapabilityBoundingSet = [
          "CAP_CHOWN"
          "CAP_DAC_OVERRIDE"
          "CAP_DAC_READ_SEARCH"
          "CAP_FOWNER"
          "CAP_FSETID"
          "CAP_SYS_ADMIN"
        ];
        LimitCORE = 0;
        UMask = "0077";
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
        HOME_AGENTS_HELPER_CPU = toString cfg.cpu;
        HOME_AGENTS_HELPER_MEMORY_MIB = toString cfg.memory;
        HOME_AGENTS_HELPER_ATTACHMENT_SOURCE_ROOT = attachmentRoot;
      }
      // lib.optionalAttrs (cfg.piSettings != null) {
        HOME_AGENTS_HELPER_PI_SETTINGS = toString piSettingsFile;
      }
      // lib.optionalAttrs (cfg.agentsMd != null) {
        HOME_AGENTS_HELPER_AGENTS_MD = toString agentsMdFile;
      };
    };

    systemd.services.home-agents-mcp = lib.mkIf cfg.mcp.enable {
      description = "home-agents MCP adapter";
      wantedBy = [ "multi-user.target" ];
      after = [ "home-agents.service" ];
      wants = [ "home-agents.service" ];
      serviceConfig = {
        ExecStart = "${cfg.mcp.package}/bin/home-agents-mcp-adapter";
        DynamicUser = true;
        Restart = "on-failure";
        NoNewPrivileges = true;
        PrivateTmp = true;
        ProtectHome = true;
        ProtectSystem = "strict";
        RestrictSUIDSGID = true;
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
      }
      // lib.optionalAttrs (cfg.mcp.accessTeamDomain != null && cfg.mcp.accessAudience != null) {
        HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN = cfg.mcp.accessTeamDomain;
        HOME_AGENTS_MCP_ACCESS_AUD = cfg.mcp.accessAudience;
      }
      // lib.optionalAttrs (cfg.mcp.accessCertsUrl != null) {
        HOME_AGENTS_MCP_ACCESS_CERTS_URL = cfg.mcp.accessCertsUrl;
      };
    };

    systemd.services.home-agents = {
      description = "home-agents task API";
      wantedBy = [ "multi-user.target" ];
      after = [
        "network.target"
      ]
      ++ lib.optional cfg.containerHelper.enable "home-agents-container-helper.socket";
      requires = lib.optional cfg.containerHelper.enable "home-agents-container-helper.socket";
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
        ReadWritePaths = [
          cfg.workspaceRoot
          cfg.logRoot
          cfg.home
        ]
        ++ lib.optional (cfg.attachments.root != null) attachmentRoot
        ++ lib.optional (databaseDirectory != null) databaseDirectory;
      }
      // lib.optionalAttrs ((cfg.piSettings != null || cfg.agentsMd != null) && cfg.runner == "local") {
        ExecStartPre = "${installAgentFiles}";
      };
      path = [
        pkgs.coreutils
        pkgs.bash
        pkgs.git
        pkgs.openssh
      ]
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
        HOME_AGENTS_ATTACHMENTS_ENABLED = if cfg.attachments.enable then "1" else "0";
        HOME_AGENTS_ATTACHMENT_IMAGE_MODELS = lib.concatStringsSep "," cfg.attachments.imageModels;
      }
      // lib.optionalAttrs (cfg.attachments.root != null) {
        HOME_AGENTS_ATTACHMENT_ROOT = attachmentRoot;
      }
      // lib.optionalAttrs (cfg.runner == "nspawn" && cfg.containerHelper.enable) {
        HOME_AGENTS_HELPER_SOCKET = cfg.containerHelper.socketPath;
      }
      // lib.optionalAttrs (cfg.databasePath != null) {
        HOME_AGENTS_DATABASE = cfg.databasePath;
      }
      // lib.optionalAttrs (cfg.agentGhOpRef != null) {
        AGENT_GH_OP_REF = cfg.agentGhOpRef;
      };
    };
  };
}
