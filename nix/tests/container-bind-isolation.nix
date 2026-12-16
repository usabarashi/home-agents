{ pkgs, rootfs }:
pkgs.testers.nixosTest {
  name = "home-agents-container-bind-isolation";

  nodes.machine = { ... }: {
    virtualisation = {
      memorySize = 2048;
      cores = 2;
      additionalPaths = [
        rootfs
        pkgs.bash
        pkgs.coreutils
        pkgs.gnugrep
      ];
    };
  };

  testScript = ''
    machine.succeed("mkdir -p /var/lib/home-agents-isolation/task-a /var/lib/home-agents-isolation/task-b")
    machine.succeed("printf 'task-a-marker\n' > /var/lib/home-agents-isolation/task-a/self-marker")
    machine.succeed("printf 'task-b-marker\n' > /var/lib/home-agents-isolation/task-b/sibling-marker")
    machine.succeed("chown -R 1000:1000 /var/lib/home-agents-isolation")

    machine.succeed(
        "systemd-nspawn --quiet --settings=no "
        "--directory ${rootfs} --volatile=overlay --as-pid2 "
        "--private-network --tmpfs /tmp "
        "--bind-ro /nix/store:/nix/store "
        "--bind /var/lib/home-agents-isolation/task-a:/workspace --chdir /workspace "
        "-- /bin/setpriv --reuid=1000 --regid=1000 --clear-groups /bin/bash -c '"
        "set -eu"
        " && /bin/grep -qx task-a-marker /workspace/self-marker"
        " && /bin/cat /workspace/self-marker | /bin/grep -qx task-a-marker"
        " && ! /bin/cat /workspace/../task-b/sibling-marker >/dev/null 2>&1"
        " && ! /bin/cat /var/lib/home-agents-isolation/task-b/sibling-marker >/dev/null 2>&1"
        " && if /bin/grep -R -q task-b-marker /workspace; then exit 1; else /bin/test \"$?\" -eq 1; fi"
        " && printf isolated > /workspace/result'"
    )

    machine.succeed("grep -qx isolated /var/lib/home-agents-isolation/task-a/result")
    machine.succeed("grep -qx task-b-marker /var/lib/home-agents-isolation/task-b/sibling-marker")
  '';
}
