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
    machine.succeed("chown 1000:1000 /tmp/home-agents-workspace")
    machine.succeed(
        "systemd-nspawn --quiet --settings=no "
        "--directory ${rootfs} --volatile=overlay --as-pid2 "
        "--private-network --tmpfs /tmp "
        "--bind-ro /nix/store:/nix/store "
        "--bind /tmp/home-agents-workspace:/workspace --chdir /workspace "
        "-- /bin/setpriv --reuid=1000 --regid=1000 --clear-groups /bin/bash -c '"
        "/bin/fake-pi --mode json > /workspace/out.json"
        " && /bin/id -u | /bin/grep -qx 1000"
        " && /bin/touch /workspace/out"
        " && /bin/grep -E \" /nix/store .* ro,\" /proc/mounts'"
    )
    machine.succeed("test -f /tmp/home-agents-workspace/out")
    machine.succeed("${pkgs.jq}/bin/jq -e '.type == \"fake\"' /tmp/home-agents-workspace/out.json")
  '';
}
