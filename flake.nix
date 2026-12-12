{
  description = "inner-loop: self-hosted inner loop for coding agents";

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
          inner-loop-api = haskellPackage pkgs;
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
                services.inner-loop = {
                  enable = true;
                  package = pkgs.hello;
                  piPath = "/bin/pi";
                  home = "/srv/inner-loop-home";
                  workspaceRoot = "/srv/inner-loop-workspace";
                  logRoot = "/srv/inner-loop-logs";
                  containerHelper = {
                    enable = true;
                    rootfs = "/tmp/rootfs";
                  };
                  mcp = {
                    enable = true;
                    package = pkgs.hello;
                    address = "0.0.0.0";
                    allowedHosts = [ "inner-loop.test" ];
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
                      "services.inner-loop.containerHelper.workspaceRoot must not be equal to or under a user-writable directory."
                      entry.message)
                  (builtins.filter (entry: !entry.assertion) (assertions extra));
              mcpFailure = extra:
                builtins.any
                  (entry:
                    nixpkgs.lib.hasPrefix
                      "A non-loopback services.inner-loop.mcp.address requires services.inner-loop.mcp.allowedHosts."
                      entry.message)
                  (builtins.filter (entry: !entry.assertion) (assertions extra));
              rejectsWorkspace = extra: workspaceFailure extra;
              rejectsMcp = hosts: mcpFailure {
                services.inner-loop.mcp.allowedHosts = nixpkgs.lib.mkForce hosts;
              };
              safe = !(workspaceFailure { }) && !(mcpFailure { });
            in
            if
              safe
              && rejectsWorkspace { services.inner-loop.containerHelper.workspaceRoot = "/srv/inner-loop-home"; }
              && rejectsWorkspace { services.inner-loop.containerHelper.workspaceRoot = "/srv/inner-loop-workspace"; }
              && rejectsWorkspace { services.inner-loop.containerHelper.workspaceRoot = "/srv/inner-loop-logs"; }
              && rejectsWorkspace { services.inner-loop.containerHelper.workspaceRoot = "/srv/inner-loop-home/child"; }
              && rejectsWorkspace { services.inner-loop.containerHelper.workspaceRoot = "/srv//inner-loop-home/./child"; }
              && rejectsWorkspace { services.inner-loop.containerHelper.workspaceRoot = "/srv/inner-loop-home/../other"; }
              && rejectsWorkspace { services.inner-loop.home = nixpkgs.lib.mkForce "/"; }
              && !(workspaceFailure { services.inner-loop.containerHelper.workspaceRoot = "/srv/inner-loop-home-other"; })
              && rejectsMcp [ ]
              && rejectsMcp [ "" ]
              && rejectsMcp [ "   " ]
              && rejectsMcp [ " , " ]
              && rejectsMcp [ "a,b" ]
              && !(rejectsMcp [ "inner-loop.test" ])
            then
              pkgs.runCommand "inner-loop-module-eval" { } "touch $out"
            else
              throw "inner-loop module assertions did not reject unsafe workspace paths";
        }
        // {
          tla =
          pkgs.runCommand "inner-loop-tla"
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
