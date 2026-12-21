# LAN deployment for remote MCP

- Status: Temporary validation path, not the final public deployment
- Date: 2026-12-06
- Scope: Expose the MCP adapter to other machines on the trusted LAN

This procedure validates remote MCP access before infrastructure ingress exists. It deliberately leaves the HTTP API on loopback and exposes only the MCP adapter. The setup is not an authentication boundary: the MCP adapter binds `0.0.0.0` without application authentication, so anyone who can reach the MCP port can call every tool, including task submission/code execution, reading, cancellation, and publication/merge requests (merge/update still need operator approval). Protection is limited to Host allowlisting (DNS rebinding only) and the installer-managed firewall rule. Do not forward this port from the internet.

## Prerequisites

- A NixOS host on the same LAN, reachable over SSH.
- The repository source available on that host.
- A Pi executable for real tasks, or the fake Pi used by the smoke procedure below.

The API and MCP adapter bind as follows:

| Process | Bind | Port |
| --- | --- | --- |
| HTTP API | `127.0.0.1` | `18080` |
| MCP adapter | `0.0.0.0` | `18090` |

Ports `18080` and `18090` are deployment choices; adjust the environment values if they collide. The installer rejects identical `API_PORT` and `MCP_PORT` values.

## 1. Copy and build

From the development machine:

```sh
tar czf /tmp/home-agents-lan.tgz backend mcp-adapter nix specs scripts flake.nix flake.lock
ssh root@SERVER 'rm -rf /tmp/home-agents-lan && mkdir /tmp/home-agents-lan'
scp /tmp/home-agents-lan.tgz root@SERVER:/tmp/home-agents-lan/src.tgz
ssh root@SERVER 'cd /tmp/home-agents-lan && tar xzf src.tgz'
```

On the server, build both packages:

```sh
cd /tmp/home-agents-lan
nix build --no-link .#packages.x86_64-linux.default
nix build --no-link .#packages.x86_64-linux.mcp-adapter
```

## 2. Install services

The installer creates transient systemd units with `DynamicUser`, so no host user or writable checkout is required. The units disappear on reboot; rerun the installer after a reboot. `PI_PATH` defaults to `/opt/home-agents/bin/pi`; the installer stops if that path is not executable. Override it for a real Pi or create the fake Pi below.

On the server:

```sh
cd /tmp/home-agents-lan
PI_PATH=/opt/home-agents/bin/pi CLIENT_CIDR=<client-ip>/32 MCP_ALLOWED_HOSTS=<server-hostname-or-ip> bash scripts/install-lan-services.sh
```

`CLIENT_CIDR` is required and must be a valid IPv4 CIDR narrower than `/0`; the installer fails closed without it. A `/0` CIDR is refused unless explicitly overridden with `ALLOW_UNSAFE_CLIENT_CIDR=1` or `--unsafe-allow-any-client`, which prints a strong warning that every IPv4 source can reach the unauthenticated MCP adapter.

Create the fake Pi first when exercising the transport only:

```sh
mkdir -p /opt/home-agents/bin
cat >/opt/home-agents/bin/pi <<'PI'
#!/bin/sh
if [ "$1" != "--mode" ] || [ "$2" != "json" ]; then exit 1; fi
printf '%s\n' '{"type":"fake","ok":true}'
exit 0
PI
chmod 755 /opt/home-agents/bin/pi
```

`MCP_ALLOWED_HOSTS` is required for the non-loopback bind and enables Host-header validation. It accepts hostnames or IPs, optionally with a port; ports are stripped before matching. Set it to the address clients use in the MCP URL, not the client address.

The installer refuses to run if the host firewall already has a direct accept rule for the MCP port; it does not remove rules it does not own. Remove such a rule from the host configuration or manually before rerunning.

The installer owns an `HOME_AGENTS_LAN` IPv4-only `iptables` chain and starts the MCP adapter on IPv4 `0.0.0.0`. It does not configure `ip6tables` and does not expose the MCP port over IPv6; do not change the adapter bind to `::` or a dual-stack address without adding equivalent IPv6 firewall rules. Reinstalling flushes that chain, so changing `CLIENT_CIDR` removes the previous client instead of accumulating rules. The chain is runtime state; a reboot or firewall rebuild removes it, and the installer must be rerun. For persistence, manage the port in the host firewall configuration and run the services there instead; this installer refuses while a direct host rule exists.

The MCP port is unauthenticated. Allow only the intended client address; the installer requires `CLIENT_CIDR` to enforce this at the firewall. Cleanup refuses to remove the firewall chain if either unit remains active. Remove all installer-owned rules and services with:

```sh
bash scripts/install-lan-services.sh --cleanup
```

## 3. Verify from another machine

The adapter must answer both its own health check and an MCP initialize/tool call. A remote end-to-end check with the repository's client:

```sh
cd mcp-adapter
node test/e2e-client.mjs http://SERVER:18090/mcp
```

Expected result:

```text
e2e task <task_id> succeeded
```

The client calls `start_task`, polls `get_status`, and requires the task to reach `succeeded`. With the fake Pi this validates the MCP transport, API connection, task launch, log persistence, and polling path. It does not validate a real Pi session.

Check the adapter directly:

```sh
curl -fsS http://SERVER:18090/healthz
```

## 4. Operations

```sh
systemctl status home-agents-api-lan home-agents-mcp-lan
journalctl -u home-agents-api-lan -u home-agents-mcp-lan
systemctl restart home-agents-api-lan home-agents-mcp-lan
```

State is under `/var/lib/home-agents-lan` for the API unit. Re-running the installer rebuilds the units against the current store paths without deleting retained state. Stop and remove the services with:

```sh
bash scripts/install-lan-services.sh --cleanup
```

Cleanup removes the installer-owned units and firewall chain but preserves retained state under `/var/lib/home-agents-lan`.

## 5. What this does not cover

- Public TLS/authentication ingress; that is infrastructure-owned.
- Authentication on the MCP endpoint (unless you configure the NixOS module's optional Cloudflare Access JWT verification instead of this transient installer).
- A real Pi model invocation and repository checkout.
- NixOS module deployment of the MCP adapter; the module has the service definition, but this host uses transient units for the interim LAN check.

The next step after this check is the application deployment contract in `docs/deploy.md`; public ingress implementation belongs to infrastructure.
