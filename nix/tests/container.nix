{ pkgs, rootfs }:
pkgs.testers.nixosTest {
  name = "home-agents-container";

  nodes.machine = { ... }: {
    virtualisation = {
      memorySize = 2048;
      cores = 2;
      additionalPaths = [
        rootfs
        pkgs.bash
        pkgs.coreutils
        pkgs.gnugrep
        pkgs.jq
      ];
    };
  };

  testScript = ''
    machine.succeed("test -x ${rootfs}/bin/fake-pi")
    machine.succeed("mkdir -p /tmp/home-agents-workspace")
    machine.succeed("chown 590824:590824 /tmp/home-agents-workspace")
    machine.succeed("printf host-user-secret > /tmp/home-agents-workspace/host-user-file")
    machine.succeed("chown 1000:1000 /tmp/home-agents-workspace/host-user-file")
    machine.succeed("chmod 0600 /tmp/home-agents-workspace/host-user-file")
    machine.succeed(
        "systemd-nspawn --quiet --settings=no "
        "--directory ${rootfs} --volatile=overlay --as-pid2 "
        "--private-network --private-users=589824 "
        "--drop-capability=CAP_AUDIT_CONTROL,CAP_AUDIT_WRITE,CAP_FSETID,CAP_IPC_OWNER,CAP_LEASE,CAP_LINUX_IMMUTABLE,CAP_NET_BIND_SERVICE,CAP_NET_BROADCAST,CAP_NET_RAW,CAP_SETFCAP,CAP_SYS_BOOT,CAP_SYS_NICE,CAP_SYS_PTRACE,CAP_SYS_RESOURCE,CAP_SYS_TTY_CONFIG "
        "--tmpfs /tmp "
        "--bind-ro /nix/store:/nix/store "
        "--bind /tmp/home-agents-workspace:/workspace --chdir /workspace "
        "-- /bin/setpriv --reuid=1000 --regid=1000 --clear-groups "
        "--inh-caps=-all --bounding-set=-all --no-new-privs /bin/bash -c '"
        "/bin/fake-pi --mode json > /workspace/out.json"
        " && /bin/id -u | /bin/grep -qx 1000"
        " && /bin/test \"$(/bin/stat -c %u /workspace)\" = 1000"
        " && /bin/grep -Eq '^CapBnd:[[:space:]]+0+$' /proc/self/status"
        " && ! /bin/cat /workspace/host-user-file >/dev/null 2>&1"
        " && /bin/touch /workspace/out"
        " && /bin/grep -E \" /nix/store .* ro,\" /proc/mounts'"
    )
    machine.succeed("test -f /tmp/home-agents-workspace/out")
    machine.succeed("test \"$(stat -c %u /tmp/home-agents-workspace/host-user-file)\" = 1000")
    machine.succeed("${pkgs.jq}/bin/jq -e '.type == \"fake\"' /tmp/home-agents-workspace/out.json")
  '';
}
