{
  description = "home-agents: self-hosted inner loop for coding agents";

  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";

  outputs =
    { self, nixpkgs }:
    let
      systems = [
        "aarch64-darwin"
        "aarch64-linux"
        "x86_64-linux"
      ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system: f (import nixpkgs { inherit system; }));

      haskellPackage =
        pkgs:
        (pkgs.haskell.lib.overrideCabal (pkgs.haskellPackages.callPackage ./backend { }) (drv: {
          doCheck = false;
        })).overrideAttrs
          (old: {
            nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [
              pkgs.zlib.dev
              pkgs.zstd
              pkgs.xz
              pkgs.bzip2
            ];
            buildInputs = (old.buildInputs or [ ]) ++ [
              pkgs.zlib
              pkgs.zstd
              pkgs.xz
              pkgs.bzip2
            ];
          });
    in
    {
      packages = forAllSystems (
        pkgs:
        {
          default = haskellPackage pkgs;
          home-agents-api = haskellPackage pkgs;
          mcp-adapter = import ./nix/mcp-adapter.nix { inherit pkgs; };
        }
        // nixpkgs.lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
          nixos-test = import ./nix/tests/module.nix {
            inherit pkgs;
            package = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
            mcpPackage = self.packages.${pkgs.stdenv.hostPlatform.system}.mcp-adapter;
          };
          container-test = import ./nix/tests/container.nix {
            inherit pkgs;
            rootfs = self.packages.${pkgs.stdenv.hostPlatform.system}.container-rootfs;
          };
          container-bind-isolation-test = import ./nix/tests/container-bind-isolation.nix {
            inherit pkgs;
            rootfs = self.packages.${pkgs.stdenv.hostPlatform.system}.container-rootfs;
          };
          api-nspawn-test = import ./nix/tests/api-nspawn.nix {
            inherit pkgs;
            package = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
            rootfs = self.packages.${pkgs.stdenv.hostPlatform.system}.container-rootfs;
          };
          api-nspawn-failure-test = import ./nix/tests/api-nspawn.nix {
            inherit pkgs;
            package = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
            rootfs = self.packages.${pkgs.stdenv.hostPlatform.system}.container-rootfs;
            exitCode = 7;
          };
          api-nspawn-resume-test = import ./nix/tests/api-nspawn-resume.nix {
            inherit pkgs;
            package = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
            rootfs = self.packages.${pkgs.stdenv.hostPlatform.system}.container-rootfs;
          };
          helper-test = import ./nix/tests/helper.nix {
            inherit pkgs;
            package = self.packages.${pkgs.stdenv.hostPlatform.system}.default;
            rootfs = self.packages.${pkgs.stdenv.hostPlatform.system}.container-rootfs;
          };
          container-system =
            self.nixosConfigurations.${pkgs.stdenv.hostPlatform.system}.config.system.build.toplevel;
          container-rootfs = import ./nix/container-rootfs.nix {
            inherit pkgs;
            fakePi = pkgs.writeShellScriptBin "fake-pi" (import ./nix/fake-pi.nix { });
          };
        }
      );

      nixosModules.default = import ./nix/module.nix;

      nixosConfigurations = nixpkgs.lib.genAttrs [ "aarch64-linux" "x86_64-linux" ] (
        system:
        nixpkgs.lib.nixosSystem {
          modules = [ ./nix/container-system.nix ];
          specialArgs = { inherit system; };
        }
      );

      devShells = forAllSystems (pkgs: {
        default = pkgs.mkShell {
          packages = with pkgs; [
            actionlint
            cabal-install
            cabal2nix
            curl
            elmPackages.elm
            elmPackages.elm-test
            ghc
            git
            jq
            nodejs_22
            nixfmt
            prefetch-npm-deps
            shellcheck
            sqlite
            tlaplus
            zlib
            zlib.dev
            zstd
            xz
            bzip2
          ];
          LD_LIBRARY_PATH = pkgs.lib.makeLibraryPath [
            pkgs.zstd
            pkgs.xz
            pkgs.bzip2
          ];
        };
      });

      checks = forAllSystems (
        pkgs:
        {
          haskell = haskellPackage pkgs;

        }
        // nixpkgs.lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
          module-eval =
            let
              base = {
                boot.loader.grub.devices = [ "/dev/sda" ];
                fileSystems."/" = {
                  device = "/dev/sda1";
                  fsType = "ext4";
                };
                system.stateVersion = "24.05";
                services.home-agents = {
                  enable = true;
                  package = pkgs.hello;
                  runner = "nspawn";
                  piPath = "/bin/pi";
                  home = "/srv/home-agents-home";
                  workspaceRoot = "/srv/home-agents-workspace";
                  logRoot = "/srv/home-agents-logs";
                  containerHelper = {
                    enable = true;
                    rootfs = "/tmp/rootfs";
                  };
                  mcp = {
                    enable = true;
                    package = pkgs.hello;
                    address = "0.0.0.0";
                    allowedHosts = [ "home-agents.test" ];
                  };
                };
              };
              evalSystem =
                extra:
                nixpkgs.lib.nixosSystem {
                  system = pkgs.stdenv.hostPlatform.system;
                  modules = [
                    ./nix/module.nix
                    base
                    extra
                  ];
                };
              assertions = extra: (evalSystem extra).config.assertions;
              workspaceFailure =
                extra:
                builtins.any (
                  entry:
                  nixpkgs.lib.hasPrefix "services.home-agents.containerHelper.workspaceRoot must not be equal to or under a user-writable directory." entry.message
                ) (builtins.filter (entry: !entry.assertion) (assertions extra));
              mcpFailure =
                extra:
                builtins.any (
                  entry:
                  nixpkgs.lib.hasPrefix "A non-loopback services.home-agents.mcp.address requires services.home-agents.mcp.allowedHosts." entry.message
                ) (builtins.filter (entry: !entry.assertion) (assertions extra));
              rejectsWorkspace = extra: workspaceFailure extra;
              rejectsMcp =
                hosts:
                mcpFailure {
                  services.home-agents.mcp.allowedHosts = nixpkgs.lib.mkForce hosts;
                };
              assertionFailure =
                message: extra:
                builtins.any (entry: nixpkgs.lib.hasPrefix message entry.message) (
                  builtins.filter (entry: !entry.assertion) (assertions extra)
                );
              safe = !(workspaceFailure { }) && !(mcpFailure { });
              defaultSystem = evalSystem { };
              localDefaultSystem = evalSystem {
                services.home-agents.runner = nixpkgs.lib.mkForce "local";
                services.home-agents.containerHelper.enable = nixpkgs.lib.mkForce false;
              };
              localDefaultOk = builtins.all (entry: entry.assertion) localDefaultSystem.config.assertions;
              mcpIsolationOk =
                defaultSystem.config.systemd.services.home-agents-mcp.serviceConfig.DynamicUser
                && !(defaultSystem.config.systemd.services.home-agents-mcp.serviceConfig ? User)
                && !(defaultSystem.config.systemd.services.home-agents-mcp.serviceConfig ? Group);
              localSettingsSystem = evalSystem {
                services.home-agents.runner = nixpkgs.lib.mkForce "local";
                services.home-agents.containerHelper.enable = nixpkgs.lib.mkForce false;
                services.home-agents.piSettings = { };
              };
              nspawnSettingsSystem = evalSystem {
                services.home-agents.runner = "nspawn";
                services.home-agents.piSettings = { };
              };
              localAgentsMdSystem = evalSystem {
                services.home-agents.runner = nixpkgs.lib.mkForce "local";
                services.home-agents.containerHelper.enable = nixpkgs.lib.mkForce false;
                services.home-agents.agentsMd = "test instructions";
              };
              nspawnAgentsMdSystem = evalSystem {
                services.home-agents.runner = "nspawn";
                services.home-agents.agentsMd = "test instructions";
              };
              accessJwtSystem = evalSystem {
                services.home-agents.mcp.accessTeamDomain = "https://team.cloudflareaccess.com";
                services.home-agents.mcp.accessAudience = "aud-123";
              };
              accessJwtCertsSystem = evalSystem {
                services.home-agents.mcp.accessTeamDomain = "https://team.cloudflareaccess.com";
                services.home-agents.mcp.accessAudience = "aud-123";
                services.home-agents.mcp.accessCertsUrl = "https://certs.example.test/cdn-cgi/access/certs";
              };
              helperService = defaultSystem.config.systemd.services.home-agents-container-helper;
              helperEnvironment = helperService.environment;
              helperHardeningOk =
                helperService.serviceConfig.NoNewPrivileges == true
                && helperService.serviceConfig.PrivateTmp == true
                && helperService.serviceConfig.ProtectHome == true
                && helperService.serviceConfig.ProtectKernelTunables == true
                && helperService.serviceConfig.ProtectKernelModules == true
                && helperService.serviceConfig.ProtectControlGroups == true
                && helperService.serviceConfig.LimitCORE == 0
                && helperService.serviceConfig.UMask == "0077"
                && builtins.elem "AF_UNIX" helperService.serviceConfig.RestrictAddressFamilies
                && builtins.elem "CAP_SYS_ADMIN" helperService.serviceConfig.CapabilityBoundingSet
                && helperEnvironment.HOME_AGENTS_HELPER_CPU == "2"
                && helperEnvironment.HOME_AGENTS_HELPER_MEMORY_MIB == "4096";
              defaultMcpEnv = defaultSystem.config.systemd.services.home-agents-mcp.environment;
              accessJwtEnv = accessJwtSystem.config.systemd.services.home-agents-mcp.environment;
              accessJwtCertsEnv = accessJwtCertsSystem.config.systemd.services.home-agents-mcp.environment;
              accessJwtEnvOk =
                !(defaultMcpEnv ? HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN)
                && !(defaultMcpEnv ? HOME_AGENTS_MCP_ACCESS_AUD)
                && !(defaultMcpEnv ? HOME_AGENTS_MCP_ACCESS_CERTS_URL)
                && accessJwtEnv.HOME_AGENTS_MCP_ACCESS_TEAM_DOMAIN == "https://team.cloudflareaccess.com"
                && accessJwtEnv.HOME_AGENTS_MCP_ACCESS_AUD == "aud-123"
                && !(accessJwtEnv ? HOME_AGENTS_MCP_ACCESS_CERTS_URL)
                &&
                  accessJwtCertsEnv.HOME_AGENTS_MCP_ACCESS_CERTS_URL
                  == "https://certs.example.test/cdn-cgi/access/certs";
              piSettingsDefaultsOk =
                !(defaultSystem.config.systemd.services.home-agents.serviceConfig ? ExecStartPre)
                && !(
                  defaultSystem.config.systemd.services.home-agents-container-helper.environment
                    ? HOME_AGENTS_HELPER_PI_SETTINGS
                )
                && !(
                  defaultSystem.config.systemd.services.home-agents-container-helper.environment
                    ? HOME_AGENTS_HELPER_AGENTS_MD
                );
              piSettingsLocalOk =
                localSettingsSystem.config.systemd.services.home-agents.serviceConfig ? ExecStartPre;
              piSettingsNspawnOk =
                !(nspawnSettingsSystem.config.systemd.services.home-agents.serviceConfig ? ExecStartPre)
                && nspawnSettingsSystem.config.systemd.services.home-agents-container-helper.environment
                  ? HOME_AGENTS_HELPER_PI_SETTINGS;
              agentsMdLocalOk =
                localAgentsMdSystem.config.systemd.services.home-agents.serviceConfig ? ExecStartPre;
              agentsMdNspawnOk =
                !(nspawnAgentsMdSystem.config.systemd.services.home-agents.serviceConfig ? ExecStartPre)
                && nspawnAgentsMdSystem.config.systemd.services.home-agents-container-helper.environment
                  ? HOME_AGENTS_HELPER_AGENTS_MD;
            in
            if
              safe
              && rejectsWorkspace {
                services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-home";
              }
              && rejectsWorkspace {
                services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-workspace";
              }
              && rejectsWorkspace {
                services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-logs";
              }
              && rejectsWorkspace {
                services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-home/child";
              }
              && rejectsWorkspace {
                services.home-agents.containerHelper.workspaceRoot = "/srv//home-agents-home/./child";
              }
              && rejectsWorkspace {
                services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-home/../other";
              }
              && rejectsWorkspace { services.home-agents.home = nixpkgs.lib.mkForce "/"; }
              && !(workspaceFailure {
                services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-home-other";
              })
              && rejectsMcp [ ]
              && rejectsMcp [ "" ]
              && rejectsMcp [ "   " ]
              && rejectsMcp [ " , " ]
              && rejectsMcp [ "a,b" ]
              && !(rejectsMcp [ "home-agents.test" ])
              && assertionFailure "services.home-agents.user must not be root." {
                services.home-agents.user = "root";
              }
              && assertionFailure "services.home-agents.group must not be root." {
                services.home-agents.group = "root";
              }
              && assertionFailure "services.home-agents.user and group must not use UID/GID 0 or 1000" {
                services.home-agents.user = "uid-1000";
                users.users."uid-1000".uid = 1000;
              }
              && assertionFailure "services.home-agents.user and group must not use UID/GID 0 or 1000" {
                services.home-agents.group = "gid-1000";
                users.groups."gid-1000".gid = 1000;
              }
              &&
                assertionFailure
                  "services.home-agents.runner = \"local\" cannot be combined with services.home-agents.containerHelper.enable"
                  {
                    services.home-agents.runner = nixpkgs.lib.mkForce "local";
                  }
              && !(assertionFailure
                "services.home-agents.runner = \"local\" cannot be combined with services.home-agents.containerHelper.enable"
                {
                  services.home-agents.runner = "nspawn";
                }
              )
              && assertionFailure "services.home-agents.containerHelper.workspaceRoot must not be /." {
                services.home-agents.containerHelper.workspaceRoot = "/";
              }
              &&
                assertionFailure
                  "services.home-agents.allowedHosts entries must be non-empty and must not contain commas."
                  {
                    services.home-agents.allowedHosts = [ "a,b" ];
                  }
              &&
                assertionFailure
                  "services.home-agents.allowedHosts entries must be non-empty and must not contain commas."
                  {
                    services.home-agents.allowedHosts = [ " " ];
                  }
              && assertionFailure "services.home-agents.mcp.apiUrl must be an HTTPS origin" {
                services.home-agents.mcp.apiUrl = "http://mcp.example:8080";
              }
              && assertionFailure "services.home-agents.mcp.apiUrl must be an HTTPS origin" {
                services.home-agents.mcp.apiUrl = "http://127.0.0.1.evil:8080";
              }
              && assertionFailure "services.home-agents.mcp.apiUrl must be an HTTPS origin" {
                services.home-agents.mcp.apiUrl = "https://mcp.example/path";
              }
              && !(assertionFailure "services.home-agents.mcp.apiUrl must be an HTTPS origin" {
                services.home-agents.mcp.apiUrl = "https://mcp.example";
              })
              && !(assertionFailure "services.home-agents.mcp.apiUrl must be an HTTPS origin" {
                services.home-agents.mcp.apiUrl = "http://localhost:8080";
              })
              && assertionFailure "services.home-agents.mcp.port must be distinct" {
                services.home-agents.mcp.port = nixpkgs.lib.mkForce 8080;
              }
              &&
                assertionFailure
                  "services.home-agents.containerHelper.store must be /nix/store when piSettings or agentsMd is used with the nspawn runner."
                  {
                    services.home-agents.runner = "nspawn";
                    services.home-agents.piSettings = { };
                    services.home-agents.containerHelper.store = "/other-store";
                  }
              &&
                assertionFailure
                  "services.home-agents.containerHelper.store must be /nix/store when piSettings or agentsMd is used with the nspawn runner."
                  {
                    services.home-agents.runner = "nspawn";
                    services.home-agents.agentsMd = "test instructions";
                    services.home-agents.containerHelper.store = "/other-store";
                  }
              &&
                assertionFailure
                  "services.home-agents.mcp.accessTeamDomain and services.home-agents.mcp.accessAudience must be set together."
                  {
                    services.home-agents.mcp.accessTeamDomain = "https://team.cloudflareaccess.com";
                  }
              &&
                assertionFailure
                  "services.home-agents.mcp.accessTeamDomain and services.home-agents.mcp.accessAudience must be set together."
                  {
                    services.home-agents.mcp.accessAudience = "aud-123";
                  }
              &&
                assertionFailure
                  "services.home-agents.mcp.accessCertsUrl requires services.home-agents.mcp.accessTeamDomain and services.home-agents.mcp.accessAudience."
                  {
                    services.home-agents.mcp.accessCertsUrl = "https://certs.example.test/cdn-cgi/access/certs";
                  }
              && assertionFailure "services.home-agents.mcp.accessTeamDomain must be an HTTPS origin" {
                services.home-agents.mcp.accessTeamDomain = "http://team.cloudflareaccess.com";
                services.home-agents.mcp.accessAudience = "aud-123";
              }
              && assertionFailure "services.home-agents.mcp.accessCertsUrl must be an HTTPS URL" {
                services.home-agents.mcp.accessTeamDomain = "https://team.cloudflareaccess.com";
                services.home-agents.mcp.accessAudience = "aud-123";
                services.home-agents.mcp.accessCertsUrl = "http://certs.example.test/certs";
              }
              && assertionFailure "services.home-agents.mcp.accessAudience must be non-empty" {
                services.home-agents.mcp.accessTeamDomain = "https://team.cloudflareaccess.com";
                services.home-agents.mcp.accessAudience = " ";
              }
              && !(assertionFailure "services.home-agents.mcp.accessTeamDomain must be an HTTPS origin" {
                services.home-agents.mcp.accessTeamDomain = "https://team.cloudflareaccess.com/";
                services.home-agents.mcp.accessAudience = "aud-123";
              })
              && piSettingsDefaultsOk
              && piSettingsLocalOk
              && piSettingsNspawnOk
              && agentsMdLocalOk
              && agentsMdNspawnOk
              && accessJwtEnvOk
              && helperHardeningOk
              && localDefaultOk
              && mcpIsolationOk
            then
              pkgs.runCommand "home-agents-module-eval" { } "touch $out"
            else
              throw "home-agents module assertions did not reject unsafe workspace paths";
        }
        // {
          tla =
            pkgs.runCommand "home-agents-tla"
              {
                nativeBuildInputs = [
                  (haskellPackage pkgs)
                  pkgs.nodejs_22
                  pkgs.tlaplus
                ];
                TRACE_REPLAY = "${haskellPackage pkgs}/bin/trace-replay";
              }
              ''
                cp -r ${self} source
                cd source
                export HOME=$TMPDIR
                bash scripts/check-tla.sh specs/TaskStateMachine.small.cfg
                bash scripts/check-tla-traces.sh
                bash scripts/check-container-helper-tla.sh
                bash scripts/check-launch-recovery-tla.sh
                bash scripts/check-launch-recovery-trace.sh
                bash scripts/check-repository-startup-tla.sh
                bash scripts/check-repository-startup-mutations.sh
                bash scripts/check-tla-mutations.sh
                touch $out
              '';
        }
      );

      formatter = forAllSystems (pkgs: pkgs.nixfmt);
    };
}
