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
        (pkgs.haskell.lib.overrideCabal (pkgs.haskellPackages.callPackage ./backend { })
          (drv: {
            doCheck = false;
          })
        ).overrideAttrs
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
            prefetch-npm-deps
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
              assertions = extra: (nixpkgs.lib.nixosSystem {
                system = pkgs.stdenv.hostPlatform.system;
                modules = [
                  ./nix/module.nix
                  base
                  extra
                ];
              }).config.assertions;
              workspaceFailure = extra:
                builtins.any
                  (entry:
                    nixpkgs.lib.hasPrefix
                      "services.home-agents.containerHelper.workspaceRoot must not be equal to or under a user-writable directory."
                      entry.message)
                  (builtins.filter (entry: !entry.assertion) (assertions extra));
              mcpFailure = extra:
                builtins.any
                  (entry:
                    nixpkgs.lib.hasPrefix
                      "A non-loopback services.home-agents.mcp.address requires services.home-agents.mcp.allowedHosts."
                      entry.message)
                  (builtins.filter (entry: !entry.assertion) (assertions extra));
              rejectsWorkspace = extra: workspaceFailure extra;
              rejectsMcp = hosts: mcpFailure {
                services.home-agents.mcp.allowedHosts = nixpkgs.lib.mkForce hosts;
              };
              assertionFailure = message: extra:
                builtins.any
                  (entry:
                    nixpkgs.lib.hasPrefix message entry.message)
                  (builtins.filter (entry: !entry.assertion) (assertions extra));
              brokerBase = broker: {
                services.home-agents.githubBroker = {
                  enable = true;
                  mode = "public-read-only";
                } // broker;
              };
              gatewayBase = {
                services.home-agents.githubGateway = {
                  enable = true;
                  url = "https://gateway.example";
                  caFile = "/run/gateway/ca.crt";
                  clientCertificateFile = "/run/gateway/client.crt";
                  clientKeyFile = "/run/gateway/client.key";
                };
              };
              gatewayWith = url: {
                services.home-agents.githubGateway =
                  gatewayBase.services.home-agents.githubGateway // { inherit url; };
              };
              safe = !(workspaceFailure { }) && !(mcpFailure { });
            in
            if
              safe
              && rejectsWorkspace { services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-home"; }
              && rejectsWorkspace { services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-workspace"; }
              && rejectsWorkspace { services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-logs"; }
              && rejectsWorkspace { services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-home/child"; }
              && rejectsWorkspace { services.home-agents.containerHelper.workspaceRoot = "/srv//home-agents-home/./child"; }
              && rejectsWorkspace { services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-home/../other"; }
              && rejectsWorkspace { services.home-agents.home = nixpkgs.lib.mkForce "/"; }
              && !(workspaceFailure { services.home-agents.containerHelper.workspaceRoot = "/srv/home-agents-home-other"; })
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
              && assertionFailure "services.home-agents.containerHelper.workspaceRoot must not be /." {
                services.home-agents.containerHelper.workspaceRoot = "/";
              }
              && assertionFailure "services.home-agents.allowedHosts entries must be non-empty and must not contain commas." {
                services.home-agents.allowedHosts = [ "a,b" ];
              }
              && assertionFailure "services.home-agents.allowedHosts entries must be non-empty and must not contain commas." {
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
              && !(assertionFailure "services.home-agents.githubBroker.user must not be root." (brokerBase { }))
              && assertionFailure "services.home-agents.githubBroker.user must not be root." (brokerBase {
                user = "root";
              })
              && assertionFailure "services.home-agents.githubBroker.group must not be root." (brokerBase {
                group = "root";
              })
              && assertionFailure "services.home-agents.githubBroker.group must be distinct from services.home-agents.group." (brokerBase {
                group = "home-agents";
              })
              && assertionFailure "services.home-agents.githubBroker.databasePath must be an absolute file path" (brokerBase {
                databasePath = "/srv/home-agents-home/broker.db";
              })
              && assertionFailure "services.home-agents.githubBroker.databasePath must be an absolute file path" (brokerBase {
                databasePath = "/srv/home-agents-workspace/broker.db";
              })
              && assertionFailure "services.home-agents.githubBroker.databasePath must be an absolute file path" (brokerBase {
                databasePath = "/srv/home-agents-logs/broker.db";
              })
              && assertionFailure "services.home-agents.githubBroker.databasePath must be an absolute file path" (brokerBase {
                databasePath = "/nix/store/example/broker.db";
              })
              && assertionFailure "services.home-agents.githubBroker.databasePath must be an absolute file path" (brokerBase {
                databasePath = "/broker.db";
              })
              && !(assertionFailure "services.home-agents.githubBroker.databasePath must be an absolute file path" (brokerBase {
                databasePath = "/var/lib/custom-broker/broker.db";
              }))
              && assertionFailure "services.home-agents.githubBroker.socketDirectory must not overlap" (brokerBase {
                socketDirectory = "/run/home-agents";
              })
              && assertionFailure "services.home-agents.githubBroker.socketDirectory must not overlap" (brokerBase {
                socketDirectory = "/run/home-agents/nested";
              })
              && assertionFailure "services.home-agents.githubBroker.databasePath and socketDirectory must be absolute" (brokerBase {
                socketDirectory = "/run/../etc";
              })
              && !(assertionFailure "services.home-agents.githubBroker.socketDirectory must not overlap" (brokerBase {
                socketDirectory = "/run/home-agents-github-broker";
              }))
              && assertionFailure "services.home-agents.githubBroker.apiBaseUrl must be an HTTPS origin" (brokerBase {
                apiBaseUrl = "https://api.github.com/v1";
              })
              && assertionFailure "services.home-agents.githubBroker.apiBaseUrl must be an HTTPS origin" (brokerBase {
                apiBaseUrl = "https://api.github.com\n";
              })
              && assertionFailure "services.home-agents.githubGateway.url must be an HTTPS origin" (gatewayWith "https://gateway.example/v1")
              && assertionFailure "services.home-agents.githubGateway.url must be an HTTPS origin" (gatewayWith "https://gateway.example\n")
              && !(assertionFailure "services.home-agents.githubGateway.url must be an HTTPS origin" gatewayBase)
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
                pkgs.nodejs_22
                pkgs.tlaplus
              ];
            }
            ''
              cp -r ${self} source
              cd source
              export HOME=$TMPDIR
              bash scripts/check-tla.sh specs/TaskStateMachine.small.cfg
              bash scripts/check-container-helper-tla.sh
              bash scripts/check-launch-recovery-tla.sh
              bash scripts/check-launch-recovery-trace.sh
              bash scripts/check-repository-startup-tla.sh
              bash scripts/check-repository-startup-mutations.sh
              bash scripts/check-tla-mutations.sh
              touch $out
            '';
      });

      formatter = forAllSystems (pkgs: pkgs.nixfmt);
    };
}
