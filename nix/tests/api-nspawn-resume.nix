{ pkgs, package, rootfs }:
let
  testRootfs = pkgs.runCommand "inner-loop-api-resume-rootfs" { } ''
    cp -r ${rootfs} $out
    chmod -R u+w $out
    rm -f $out/bin/pi
    cat > $out/bin/pi <<'EOP'
#!${pkgs.bash}/bin/bash
exec 2> /workspace/pi-stderr
set -eux
session_dir=""
session_id=""
prompt=""
while [ "$#" -gt 0 ]; do
  case "$1" in
    --session-dir) session_dir="$2"; shift 2 ;;
    --session-id) session_id="$2"; shift 2 ;;
    --) shift; prompt="$*"; break ;;
    *) shift ;;
  esac
done
[ -n "$session_dir" ] && [ -n "$session_id" ] || exit 2
session_file="$session_dir/session.jsonl"
if [[ "$prompt" == *"Continue the previous task"* ]]; then
  [ -f "$session_file" ] || exit 6
  content=$(<"$session_file")
  [[ "$content" == *conversation-marker* && "$content" == *"\"id\":\"$session_id\""* ]] || exit 3
  : > .resume-marker-seen
  : > .resume-ready
  while [ ! -f .resume-release ]; do /bin/sleep 0.1; done
else
  [ ! -e "$session_file" ] || exit 7
  printf '{"type":"session","version":3,"id":"%s","cwd":"/workspace"}\n' "$session_id" > "$session_file"
  printf '{"type":"message","content":"conversation-marker"}\n' >> "$session_file"
  : > .first-ready
  while [ ! -f .first-release ]; do /bin/sleep 0.1; done
fi
/bin/sleep 1
exit 0
EOP
    chmod +x $out/bin/pi
  '';
in
pkgs.testers.nixosTest {
  name = "inner-loop-api-nspawn-resume";
  nodes.machine = { ... }: {
    imports = [ ../module.nix ];
    services.inner-loop = {
      enable = true;
      inherit package;
      runner = "nspawn";
      piPath = "/bin/pi";
      model = "test/model";
      home = "/var/lib/inner-loop-test-home";
      containerHelper = { enable = true; rootfs = testRootfs; };
    };
  };
  testScript = ''
    import json
    import shlex
    import time

    machine.wait_for_unit("inner-loop-container-helper.socket")
    machine.wait_for_unit("inner-loop.service")
    machine.wait_for_open_port(8080)

    def post(path, body):
        return machine.succeed(
            "${pkgs.curl}/bin/curl --fail-with-body -sS -X POST http://127.0.0.1:8080" + path + " "
            "-H 'Content-Type: application/json' -H 'X-Inner-Loop-Client: nixos-test' "
            "--data " + shlex.quote(body))

    def active_task_unit():
        output = machine.succeed("systemctl list-units --all --plain --no-legend 'inner-loop-task-*' --no-pager || true")
        units = [line.split()[0] for line in output.splitlines() if len(line.split()) > 2 and line.split()[2] == "active"]
        assert units, output
        return units[0]

    def task_state(task_id):
        return machine.succeed(
            "${pkgs.curl}/bin/curl -fsS http://127.0.0.1:8080/v1/tasks/" + task_id
            + " | ${pkgs.jq}/bin/jq -r .state").strip()

    def diagnose(task_id):
        task_root = "/var/lib/inner-loop-helper/" + task_id
        print("task detail: " + machine.succeed("${pkgs.curl}/bin/curl -fsS http://127.0.0.1:8080/v1/tasks/" + task_id))
        print("task logs: " + machine.succeed("${pkgs.curl}/bin/curl -fsS 'http://127.0.0.1:8080/v1/tasks/" + task_id + "/logs?limit=100'"))
        print("api journal: " + machine.succeed("journalctl -u inner-loop --no-pager -n 100"))
        print("helper journal: " + machine.succeed("journalctl -u inner-loop-container-helper --no-pager -n 100"))
        print("task journal: " + machine.succeed("journalctl -u 'inner-loop-task-*' --no-pager -n 200 || true"))
        print("task units: " + machine.succeed("systemctl list-units 'inner-loop-task-*' --all --no-pager || true"))
        print("task tree: " + machine.succeed("find " + shlex.quote("/var/lib/inner-loop-helper") + " -maxdepth 3 -path *" + task_id + "* -printf '%M %u:%g %p\\n'"))
        stderr_path = task_root + "/pi-stderr"
        if machine.execute("test -f " + shlex.quote(stderr_path))[0] == 0:
            print("pi stderr: " + machine.succeed("cat " + shlex.quote(stderr_path)))

    def wait_for_terminal(task_id):
        state = ""
        for _ in range(600):
            state = task_state(task_id)
            if state in ("succeeded", "failed", "cancelled"):
                return state
            time.sleep(0.1)
        diagnose(task_id)
        raise AssertionError("task did not reach a terminal state: " + state)

    response = json.loads(post("/v1/tasks", '{"prompt":"first"}'))
    task_id = response["task_id"]
    workspace = "/var/lib/inner-loop-helper/" + task_id
    session_file = "/var/lib/inner-loop-helper/sessions/" + task_id + "/session.jsonl"
    machine.wait_for_file(workspace + "/.first-ready")
    first_unit = active_task_unit()
    first_invocation = machine.succeed("systemctl show -p InvocationID --value " + shlex.quote(first_unit)).strip()
    assert first_invocation, first_unit
    machine.succeed("printf x > " + shlex.quote(workspace + "/.first-release"))
    state = wait_for_terminal(task_id)
    if state != "succeeded":
        diagnose(task_id)
    assert state == "succeeded", state

    machine.succeed("test -f " + shlex.quote(session_file))
    machine.succeed("grep -q conversation-marker " + shlex.quote(session_file))
    machine.succeed("test ! -e " + shlex.quote(workspace + "/.resume-marker-seen"))

    response = json.loads(post("/v1/tasks/" + task_id + "/resume", "{}"))
    assert response["task_id"] == task_id, response
    assert response["state"] == "queued", response
    machine.wait_for_file(workspace + "/.resume-ready")
    second_unit = active_task_unit()
    second_invocation = machine.succeed("systemctl show -p InvocationID --value " + shlex.quote(second_unit)).strip()
    assert second_invocation, second_unit
    assert second_invocation != first_invocation, (first_invocation, second_invocation)
    machine.succeed("printf x > " + shlex.quote(workspace + "/.resume-release"))
    resumed = wait_for_terminal(task_id)
    if resumed != "succeeded":
        diagnose(task_id)
    assert resumed == "succeeded", resumed
    machine.succeed("test -f " + shlex.quote(workspace + "/.resume-marker-seen"))
  '';
}
