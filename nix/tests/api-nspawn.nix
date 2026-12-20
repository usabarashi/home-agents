{
  pkgs,
  package,
  rootfs,
  exitCode ? 0,
}:
let
  testRootfs = pkgs.runCommand "home-agents-api-rootfs" { } ''
        cp -r ${rootfs} $out
        chmod -R u+w $out
        cat > $out/bin/pi <<'EOP'
    #!${pkgs.bash}/bin/bash
    agent_dir="''${PI_CODING_AGENT_DIR:-}"
    [ "$agent_dir" = "/tmp/pi-agent" ] || exit 8
    [ -f "$agent_dir/settings.json" ] || exit 9
    /bin/grep -F '"defaultTools":["+codemode"]' "$agent_dir/settings.json" > /dev/null || exit 10
    [ -f "$agent_dir/AGENTS.md" ] || exit 11
    /bin/grep -F '# Nspawn agent instructions' "$agent_dir/AGENTS.md" > /dev/null || exit 12
    /bin/sleep 1
    exit ${toString exitCode}
    EOP
        chmod +x $out/bin/pi
  '';
in
pkgs.testers.nixosTest {
  name = "home-agents-api-nspawn";
  nodes.machine = { ... }: {
    imports = [ ../module.nix ];
    services.home-agents = {
      enable = true;
      inherit package;
      runner = "nspawn";
      piPath = "/bin/pi";
      model = "test/model";
      piSettings = {
        defaultTools = [ "+codemode" ];
        defaultProjectTrust = "never";
      };
      agentsMd = ''
        # Nspawn agent instructions
      '';
      home = "/var/lib/home-agents-test-home";
      containerHelper = {
        enable = true;
        rootfs = testRootfs;
      };
    };
  };
  testScript = ''
    import json
    import time
    machine.wait_for_unit("home-agents-container-helper.socket")
    machine.wait_for_unit("home-agents.service")
    machine.wait_for_open_port(8080)
    response = machine.succeed(
        "${pkgs.curl}/bin/curl -fsS -X POST http://127.0.0.1:8080/v1/tasks "
        "-H 'Content-Type: application/json' -H 'X-Home-Agents-Client: nixos-test' "
        "--data '{\"prompt\":\"nspawn smoke\"}'")
    task_id = json.loads(response)["task_id"]
    state = ""
    for _ in range(300):
        state = machine.succeed(
            "${pkgs.curl}/bin/curl -fsS http://127.0.0.1:8080/v1/tasks/" + task_id
            + " | ${pkgs.jq}/bin/jq -r .state").strip()
        if state in ("succeeded", "failed", "cancelled"):
            break
        time.sleep(0.1)
    expected = "${if exitCode == 0 then "succeeded" else "failed"}"
    assert state == expected, state
    actual = machine.succeed(
        "${pkgs.curl}/bin/curl -fsS http://127.0.0.1:8080/v1/tasks/" + task_id
        + " | ${pkgs.jq}/bin/jq -r .exit.code").strip()
    assert actual == "${toString exitCode}", actual
  '';
}
