{
  pkgs,
  package,
  mcpPackage,
}:
let
  fakePi = pkgs.writeShellScript "fake-pi" (
    import ../fake-pi.nix {
      expectedHome = "/var/lib/home-agents-test-home";
      expectedModel = "test/model";
    }
  );
in
pkgs.testers.nixosTest {
  name = "home-agents-module";

  nodes.machine = { ... }: {
    imports = [ ../module.nix ];
    services.home-agents = {
      enable = true;
      inherit package;
      piPath = "${fakePi}";
      model = "test/model";
      piSettings = {
        defaultTools = [ "+codemode" ];
        defaultProjectTrust = "never";
        compaction.reserveTokens = 8192;
      };
      agentsMd = ''
        Run the verification commands.
      '';
      home = "/var/lib/home-agents-test-home";
      mcp = {
        enable = true;
        package = mcpPackage;
        address = "127.0.0.1";
        port = 8090;
        allowedHosts = [ "home-agents.test" ];
      };
    };
  };

  testScript = ''
    import json
    import time

    machine.wait_for_unit("home-agents.service")
    machine.wait_for_unit("home-agents-mcp.service")
    machine.wait_for_open_port(8080)
    machine.wait_for_open_port(8090)
    machine.succeed("${pkgs.curl}/bin/curl -fsS http://127.0.0.1:8080/healthz")
    machine.succeed("${pkgs.curl}/bin/curl -fsS -H 'Host: home-agents.test' http://127.0.0.1:8090/healthz")
    machine.succeed("systemctl show home-agents-mcp.service -p Environment | grep -F HOME_AGENTS_MCP_ALLOWED_HOSTS=home-agents.test");
    machine.succeed("systemctl show home-agents-mcp.service -p DynamicUser --value | grep -x yes");
    api_uid = machine.succeed("stat -c %u /proc/$(systemctl show -p MainPID --value home-agents.service)").strip()
    mcp_uid = machine.succeed("stat -c %u /proc/$(systemctl show -p MainPID --value home-agents-mcp.service)").strip()
    assert api_uid and mcp_uid and api_uid != mcp_uid, (api_uid, mcp_uid)
    machine.succeed("${pkgs.curl}/bin/curl -sS -o /dev/null -w '%{http_code}' -H 'Host: evil.example' http://127.0.0.1:8090/healthz | ${pkgs.gnugrep}/bin/grep -F 403");
    machine.succeed(
        "${pkgs.curl}/bin/curl -fsS -X POST http://127.0.0.1:8090/mcp "
        "-H 'Content-Type: application/json' "
        "-H 'Accept: application/json, text/event-stream' "
        "-H 'Host: home-agents.test' "
        "--data '{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\","
        "\"params\":{\"protocolVersion\":\"2025-06-18\",\"capabilities\":{},"
        "\"clientInfo\":{\"name\":\"nixos-test\",\"version\":\"0.1\"}}}' "
        "| ${pkgs.gnugrep}/bin/grep -F '\"serverInfo\"'"
    )
    machine.succeed("test \"$(stat -c %U /var/lib/home-agents-test-home)\" = home-agents")
    machine.succeed("systemctl show home-agents.service -p Environment | grep -F HOME=/var/lib/home-agents-test-home")
    machine.succeed("test -f /var/lib/home-agents-test-home/.pi/agent/settings.json")
    machine.succeed("test \"$(stat -c %U /var/lib/home-agents-test-home/.pi/agent/settings.json)\" = home-agents")
    machine.succeed("test \"$(stat -c %a /var/lib/home-agents-test-home/.pi/agent/settings.json)\" = 600")
    machine.succeed(
        "${pkgs.jq}/bin/jq -e '.defaultTools == [\"+codemode\"] and .defaultProjectTrust == \"never\" and .compaction.reserveTokens == 8192' "
        "/var/lib/home-agents-test-home/.pi/agent/settings.json"
    )
    machine.succeed("test -f /var/lib/home-agents-test-home/.pi/agent/AGENTS.md")
    machine.succeed("test \"$(stat -c %U /var/lib/home-agents-test-home/.pi/agent/AGENTS.md)\" = home-agents")
    machine.succeed("test \"$(stat -c %a /var/lib/home-agents-test-home/.pi/agent/AGENTS.md)\" = 600")
    machine.succeed("grep -F 'Run the verification commands.' /var/lib/home-agents-test-home/.pi/agent/AGENTS.md")

    response = machine.succeed(
        "${pkgs.curl}/bin/curl -fsS -X POST http://127.0.0.1:8080/v1/tasks "
        "-H 'Content-Type: application/json' "
        "-H 'X-Home-Agents-Client: nixos-test' "
        "--data '{\"prompt\":\"smoke\"}'"
    )
    task_id = json.loads(response)["task_id"]
    assert task_id

    state = ""
    for _ in range(100):
        state = machine.succeed(
            "${pkgs.curl}/bin/curl -fsS http://127.0.0.1:8080/v1/tasks/" + task_id
            + " | ${pkgs.jq}/bin/jq -r .state"
        ).strip()
        if state == "succeeded":
            break
        time.sleep(0.1)
    assert state == "succeeded", state
  '';
}
