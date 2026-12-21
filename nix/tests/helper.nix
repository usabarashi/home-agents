{
  pkgs,
  package,
  rootfs,
}:
let
  helperRootfs = pkgs.runCommand "home-agents-helper-rootfs" { } ''
        cp -r ${rootfs} $out
        chmod -R u+w $out
        cat > $out/bin/pi <<EOF
    #!${pkgs.bash}/bin/bash
    while :; do /bin/sleep 1; done
    EOF
        chmod +x $out/bin/pi
  '';
  helperClient = pkgs.writeText "home-agents-helper-client.py" ''
    import json
    import socket
    import sys
    import time

    payload = json.loads(sys.argv[1])
    op = str(payload.get("op"))
    task = str(payload.get("task_id"))

    def fail(message):
        sys.stderr.write(message + "\n")
        sys.exit(1)

    client = socket.socket(socket.AF_UNIX, socket.SOCK_STREAM)
    client.settimeout(30)
    deadline = time.monotonic() + 30
    try:
        client.connect("/run/home-agents/helper.sock")
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            fail(f"helper request timed out before send for {op} {task}")
        client.settimeout(remaining)
        client.sendall(sys.argv[1].encode() + b"\n")
        client.shutdown(socket.SHUT_WR)
    except OSError as error:
        fail(f"helper request failed for {op} {task}: {error}")

    response = b""
    while b"\n" not in response:
        remaining = deadline - time.monotonic()
        if remaining <= 0:
            fail(f"helper response timed out for {op} {task}")
        client.settimeout(remaining)
        try:
            chunk = client.recv(4096)
        except OSError as error:
            fail(f"helper response failed for {op} {task}: {error}")
        if not chunk:
            break
        response += chunk
    client.close()

    if not response.endswith(b"\n"):
        fail(f"helper returned no complete response for {op} {task}")
    sys.stdout.write(response.decode())
  '';
in
pkgs.testers.nixosTest {
  name = "home-agents-container-helper";

  nodes.machine = { ... }: {
    imports = [ ../module.nix ];
    services.home-agents = {
      enable = true;
      inherit package;
      runner = "nspawn";
      piPath = "/bin/pi";
      model = "test/model";
      home = "/var/lib/home-agents-test-home";
      containerHelper = {
        enable = true;
        rootfs = helperRootfs;
        workspaceRoot = "/srv/home-agents-untrusted/workspace";
      };
    };
  };

  testScript = ''
    import json
    import shlex
    import time

    def activate():
        for _ in range(50):
            status, _ = machine.execute("${pkgs.socat}/bin/socat - UNIX-CONNECT:/run/home-agents/helper.sock < /dev/null")
            if status == 0:
                break
            time.sleep(0.1)
        else:
            raise AssertionError("helper socket did not accept a connection")
        machine.wait_for_unit("home-agents-container-helper.service")

    def request(op, task):
        body = {"op": op, "task_id": task}
        if op == "start":
            body["prompt"] = "helper test prompt"
        payload = json.dumps(body)
        command = "${pkgs.python3}/bin/python3 ${helperClient} " + shlex.quote(payload)
        output = machine.succeed(
            "su -s ${pkgs.bash}/bin/bash home-agents -c " + shlex.quote(command)
        )
        if not output:
            raise AssertionError("helper returned no response for " + op + " " + task)
        return output

    machine.wait_for_unit("home-agents-container-helper.socket")
    assert machine.succeed("systemctl show -p ActiveState --value home-agents-container-helper.service").strip() == "inactive"
    machine.wait_for_file("/run/home-agents/helper.sock")
    activate()
    socket_inode = machine.succeed("stat -c %i /run/home-agents/helper.sock").strip()

    machine.succeed("mkdir -p /srv/home-agents-untrusted")
    machine.succeed("mkdir -p /srv/safe-workspace")
    machine.succeed("chmod 0755 /srv/safe-workspace")
    machine.succeed("rm -rf /srv/home-agents-untrusted/workspace")
    machine.succeed("ln -s /srv/safe-workspace /srv/home-agents-untrusted/workspace")
    machine.succeed("chmod 0755 /srv/home-agents-untrusted")

    response = json.loads(request("start", "task-2"))
    assert response["op"] == "failed", response
    assert response["message"] == "workspace_ownership_failed", response
    machine.succeed("test ! -e /srv/safe-workspace/task-2")

    machine.succeed("rm /srv/home-agents-untrusted/workspace")
    machine.succeed("mkdir -p /srv/home-agents-untrusted/workspace")
    machine.succeed("chmod 0755 /srv/home-agents-untrusted/workspace")
    machine.succeed("chmod 0777 /srv/home-agents-untrusted")

    response = json.loads(request("start", "task-1"))
    assert response["op"] == "failed", response
    assert response["message"] == "workspace_ownership_failed", response

    machine.wait_for_unit("home-agents-container-helper.service")
    machine.succeed("chmod 0755 /srv/home-agents-untrusted")
    response = json.loads(request("start", "task-1"))
    assert (response["op"], response.get("message")) == ("started", None), response
    assert machine.succeed("stat -c %i /run/home-agents/helper.sock").strip() == socket_inode


    machine.succeed("test -f /srv/home-agents-untrusted/workspace/state/task-1.json")
    machine.succeed("systemctl restart home-agents-container-helper.service")
    activate()
    machine.succeed("test -f /srv/home-agents-untrusted/workspace/state/task-1.json")

    response = json.loads(request("destroy", "task-1"))
    assert response["op"] == "destroyed", response
    machine.succeed("test ! -e /srv/home-agents-untrusted/workspace/task-1")

    machine.succeed("mkdir -p /srv/home-agents-untrusted/workspace/task-3")
    machine.succeed("touch /srv/home-agents-untrusted/workspace/task-3/sentinel")
    payload = '{"launchTaskId":"task-3","launchContainerId":"task-3","launchGeneration":99,"launchPhase":"Running","launchUnit":"home-agents-task-3-99","launchInvocation":"deadbeef"}'
    machine.succeed("printf '%s' " + shlex.quote(payload) + " > /srv/home-agents-untrusted/workspace/state/task-3.json")
    machine.succeed("systemctl restart home-agents-container-helper.service")
    activate()

    response = json.loads(request("start", "task-3"))
    assert (response["op"], response.get("message")) == ("failed", "not_ready"), response
    response = json.loads(request("destroy", "task-3"))
    assert response["op"] == "failed", response
    machine.succeed("test -e /srv/home-agents-untrusted/workspace/task-3/sentinel")
    machine.succeed("mkdir -p /srv/home-agents-untrusted/workspace/task-4")
    machine.succeed("touch /srv/home-agents-untrusted/workspace/task-4/sentinel")
    creating = '{"launchTaskId":"task-4","launchContainerId":"task-4","launchGeneration":100,"launchPhase":"Creating","launchUnit":"home-agents-task-4-100","launchInvocation":null}'
    machine.succeed("printf '%s' " + shlex.quote(creating) + " > /srv/home-agents-untrusted/workspace/state/task-4.json")
    machine.succeed("systemctl restart home-agents-container-helper.service")
    activate()

    response = json.loads(request("start", "task-4"))
    assert (response["op"], response.get("message")) == ("failed", "not_ready"), response
    response = json.loads(request("destroy", "task-4"))
    assert response["op"] == "failed", response
    machine.succeed("test -e /srv/home-agents-untrusted/workspace/task-4/sentinel")

    machine.succeed("mkdir -p /srv/home-agents-untrusted/workspace/task-5")
    machine.succeed("touch /srv/home-agents-untrusted/workspace/task-5/sentinel")
    stuck = '{"launchTaskId":"task-5","launchContainerId":"task-5","launchGeneration":77,"launchPhase":"Creating","launchUnit":"home-agents-task-5-77","launchInvocation":null}'
    machine.succeed("printf '%s' " + shlex.quote(stuck) + " > /srv/home-agents-untrusted/workspace/state/task-5.json")
    machine.succeed("touch /srv/home-agents-untrusted/workspace/state/task-5-77.accepted")
    machine.succeed("systemd-run --quiet --unit=home-agents-task-5-77 --property=Environment=HOME_AGENTS_GENERATION=77 -- bash -c 'trap \"\" TERM; while :; do /bin/sleep 1; done'")
    machine.succeed("systemctl restart home-agents-container-helper.service")
    activate()

    response = json.loads(request("destroy", "task-5"))
    assert response["op"] == "failed", response
    machine.succeed("test -e /srv/home-agents-untrusted/workspace/task-5/sentinel")
    machine.succeed("systemctl kill -s KILL home-agents-task-5-77.service")
    machine.succeed("systemctl reset-failed home-agents-task-5-77.service || true")
    machine.succeed("systemctl stop home-agents-container-helper.service")
    machine.succeed("systemctl reset-failed home-agents-container-helper.service || true")
    machine.succeed("systemctl reset-failed home-agents-container-helper.socket || true")
    machine.succeed("systemctl restart home-agents-container-helper.socket")
    machine.wait_for_unit("home-agents-container-helper.socket")
    activate()
    machine.succeed("test ! -e /srv/home-agents-untrusted/workspace/task-5/sentinel")
    machine.succeed("test ! -e /srv/home-agents-untrusted/workspace/state/task-5.json")

  '';
}
