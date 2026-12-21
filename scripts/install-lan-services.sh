#!/usr/bin/env bash
set -euo pipefail

cd "$(dirname "$0")/.."

if [ "$(id -u)" -ne 0 ]; then
  echo "run as root" >&2
  exit 1
fi

state=/var/lib/home-agents-lan
chain=HOME_AGENTS_LAN
api_port="${API_PORT:-18080}"
mcp_port="${MCP_PORT:-18090}"
client_cidr="${CLIENT_CIDR:-}"
allowed_hosts="${MCP_ALLOWED_HOSTS:-}"
cleanup=0
allow_unsafe_any_client="${ALLOW_UNSAFE_CLIENT_CIDR:-0}"

for arg in "$@"; do
  case "$arg" in
    --cleanup) cleanup=1 ;;
    --unsafe-allow-any-client) allow_unsafe_any_client=1 ;;
    *)
      echo "unknown argument: $arg" >&2
      exit 1
      ;;
  esac
done

validate_port() {
  case "$1" in
    '' | *[!0-9]* | 0*) return 1 ;;
  esac
  [ "$1" -ge 1 ] && [ "$1" -le 65535 ]
}

validate_ipv4() {
  local ip="$1" a b c d extra octet
  case "$ip" in
    *.) return 1 ;;
  esac
  local IFS=.
  read -r a b c d extra <<< "$ip" || return 1
  [ -z "${extra:-}" ] || return 1
  for octet in "$a" "$b" "$c" "$d"; do
    case "$octet" in
      '' | *[!0-9]*) return 1 ;;
      0) ;;
      0*) return 1 ;;
    esac
    [ "$octet" -le 255 ] || return 1
  done
}

validate_cidr() {
  local prefix
  case "$1" in
    */*) ;;
    *) return 1 ;;
  esac
  prefix="${1#*/}"
  case "$prefix" in
    '' | *[!0-9]* | 0?*) return 1 ;;
  esac
  [ "$prefix" -le 32 ] || return 1
  validate_ipv4 "${1%/*}"
}

if ! validate_port "$mcp_port"; then
  echo "MCP_PORT must be an integer between 1 and 65535." >&2
  exit 1
fi
if [ -n "$client_cidr" ] && ! validate_cidr "$client_cidr"; then
  echo "CLIENT_CIDR must be an IPv4 address with a /0-/32 prefix." >&2
  exit 1
fi

services_stopped() {
  for unit in home-agents-api-lan.service home-agents-mcp-lan.service; do
    active_state="$(systemctl show -p ActiveState --value "$unit" 2>/dev/null)" || return 1
    case "$active_state" in
      inactive | failed) ;;
      *) return 1 ;;
    esac
  done
  return 0
}

stop_services() {
  for unit in home-agents-api-lan.service home-agents-mcp-lan.service; do
    systemctl stop "$unit" 2>/dev/null || true
    systemctl reset-failed "$unit" 2>/dev/null || true
  done
  services_stopped
}

clear_firewall() {
  iptables -D nixos-fw -j "$chain" 2>/dev/null || true
  iptables -F "$chain" 2>/dev/null || true
  iptables -X "$chain" 2>/dev/null || true
}

check_direct_rules() {
  local rules
  rules="$(iptables -S nixos-fw)" || return 1
  rules="$(printf '%s\n' "$rules" | grep -F -- "--dport $mcp_port -j nixos-fw-accept" || true)"
  if [ -n "$rules" ]; then
    echo "refusing to modify host firewall rules for MCP port $mcp_port:" >&2
    printf '%s\n' "$rules" >&2
    echo "Remove the rule from the host firewall configuration, or remove it manually, then rerun." >&2
    return 1
  fi
}

setup_firewall() {
  clear_firewall || return 1
  iptables -N "$chain" || return 1
  iptables -I nixos-fw 1 -j "$chain" || return 1
  if [ -n "$client_cidr" ]; then
    iptables -A "$chain" -s "$client_cidr" -p tcp -m tcp --dport "$mcp_port" -j nixos-fw-accept || return 1
  fi
}

validate_state_path() {
  if [ -L "$state" ]; then
    local target
    target="$(readlink "$state")"
    if [ "$target" != "/var/lib/private/home-agents-lan" ] \
      || [ ! -d "/var/lib/private/home-agents-lan" ] \
      || [ -L "/var/lib/private/home-agents-lan" ]; then
      echo "refusing to use unexpected symlinked state directory: $state -> $target" >&2
      return 1
    fi
  elif [ -e "$state" ] && [ ! -d "$state" ]; then
    echo "refusing to use non-directory state path: $state" >&2
    return 1
  fi
  return 0
}

if [ "$cleanup" -eq 1 ]; then
  if ! validate_state_path; then
    exit 1
  fi
  if ! check_direct_rules; then
    exit 1
  fi
  if ! stop_services; then
    echo "refusing to remove firewall rules while an home-agents LAN unit is not confirmed stopped" >&2
    exit 1
  fi
  clear_firewall
  echo "Stopped LAN services and removed the installer-owned firewall chain; retained state at $state."
  exit 0
fi

if ! validate_port "$api_port"; then
  echo "API_PORT must be an integer between 1 and 65535." >&2
  exit 1
fi
if [ "$api_port" -eq "$mcp_port" ]; then
  echo "API_PORT and MCP_PORT must be distinct (both are $api_port)." >&2
  exit 1
fi

if [ -z "$client_cidr" ]; then
  echo "CLIENT_CIDR is required: the MCP adapter binds 0.0.0.0 without application authentication, so the firewall must restrict access to a trusted client." >&2
  echo "Set CLIENT_CIDR=<client-ip>/32 (or a narrower trusted subnet)." >&2
  exit 1
fi
case "$client_cidr" in
  */0)
    if [ "$allow_unsafe_any_client" != "1" ]; then
      echo "refusing CLIENT_CIDR=$client_cidr: /0 allows every IPv4 source to reach the unauthenticated MCP adapter." >&2
      echo "Use a narrower CIDR. To override intentionally, pass --unsafe-allow-any-client or set ALLOW_UNSAFE_CLIENT_CIDR=1." >&2
      exit 1
    fi
    echo "warning: UNSAFE OVERRIDE: CLIENT_CIDR=$client_cidr allows every IPv4 source to reach the unauthenticated MCP adapter on 0.0.0.0:$mcp_port." >&2
    echo "warning: any host that can reach this port can submit tasks, execute code, read state, cancel tasks, and request publication/merge operations." >&2
    ;;
esac

system="$(nix eval --impure --raw --expr 'builtins.currentSystem')"
api="$(nix build --no-link --print-out-paths ".#packages.${system}.default")"
mcp="$(nix build --no-link --print-out-paths ".#packages.${system}.mcp-adapter")"
pi_path="${PI_PATH:-/opt/home-agents/bin/pi}"

if [ ! -x "$pi_path" ]; then
  echo "Pi executable not found or not executable: $pi_path" >&2
  echo "Set PI_PATH, or create the fake Pi described in docs/deploy-lan.md." >&2
  exit 1
fi

if ! printf '%s' "$allowed_hosts" | grep -q '[^,[:space:]]'; then
  echo "MCP_ALLOWED_HOSTS must contain at least one valid host for the non-loopback MCP bind." >&2
  echo "Set it to the server hostname or IP used by MCP clients." >&2
  exit 1
fi
first_host=""
IFS=, read -ra host_values <<< "$allowed_hosts"
for raw_host in "${host_values[@]}"; do
  host="$(printf '%s' "$raw_host" | sed -e 's/^[[:space:]]*//' -e 's/[[:space:]]*$//')"
  [ -n "$host" ] || continue
  case "$host" in
    *[[:space:]]*)
      echo "MCP_ALLOWED_HOSTS contains a host with internal whitespace: $host" >&2
      exit 1
      ;;
  esac
  if [ -z "$first_host" ]; then
    first_host="$host"
  fi
done

if ! validate_state_path; then
  exit 1
fi

if ! check_direct_rules; then
  exit 1
fi

if ! stop_services; then
  echo "refusing to change firewall rules while an home-agents LAN unit is not confirmed stopped" >&2
  exit 1
fi

if ! setup_firewall; then
  echo "failed to install the LAN firewall rules" >&2
  clear_firewall
  exit 1
fi
echo "warning: MCP adapter binds 0.0.0.0:$mcp_port without application authentication; protection relies on Host allowlisting and the firewall rule for CLIENT_CIDR=$client_cidr." >&2
echo "MCP port restricted to $client_cidr"

start_services() {
  systemd-run --unit=home-agents-api-lan \
    --property=Restart=on-failure \
    --property=DynamicUser=yes \
    --property=StateDirectory=home-agents-lan \
    --property=NoNewPrivileges=yes \
    --property=PrivateTmp=yes \
    --property=ProtectHome=yes \
    --property=ProtectSystem=strict \
    --property=ReadWritePaths=/var/lib/private/home-agents-lan \
    --property=ProtectKernelTunables=yes \
    --property=ProtectKernelModules=yes \
    --property=ProtectControlGroups=yes \
    --property=RestrictSUIDSGID=yes \
    "--property=RestrictAddressFamilies=AF_INET AF_INET6 AF_UNIX AF_NETLINK" \
    --property=WorkingDirectory="$state" \
    --property=ExecStartPre="$(command -v mkdir) -p $state/workspace $state/logs" \
    --setenv=HOME="$state" \
    --setenv=HOME_AGENTS_HOST=127.0.0.1 \
    --setenv=HOME_AGENTS_PORT="$api_port" \
    --setenv=HOME_AGENTS_WORKSPACE="$state/workspace" \
    --setenv=HOME_AGENTS_LOG_ROOT="$state/logs" \
    --setenv=HOME_AGENTS_PI_PATH="$pi_path" \
    --setenv=HOME_AGENTS_MODEL=test/model \
    --setenv=HOME_AGENTS_MAX_CONCURRENCY=1 \
    --setenv=HOME_AGENTS_TIMEOUT_SECONDS=60 \
    "$api/bin/home-agents-server" || return 1

  # The installer firewall is IPv4-only iptables, so bind the adapter on IPv4 0.0.0.0 only.
  systemd-run --unit=home-agents-mcp-lan \
    --property=Restart=on-failure \
    --property=DynamicUser=yes \
    --property=NoNewPrivileges=yes \
    --property=PrivateTmp=yes \
    --property=ProtectHome=yes \
    --property=ProtectSystem=strict \
    --property=ProtectKernelTunables=yes \
    --property=ProtectKernelModules=yes \
    --property=ProtectControlGroups=yes \
    --property=RestrictSUIDSGID=yes \
    "--property=RestrictAddressFamilies=AF_INET AF_INET6 AF_UNIX AF_NETLINK" \
    --property=After=home-agents-api-lan.service \
    --setenv=HOME_AGENTS_API_URL="http://127.0.0.1:$api_port" \
    --setenv=HOME_AGENTS_MCP_HOST=0.0.0.0 \
    --setenv=HOME_AGENTS_MCP_ALLOWED_HOSTS="$allowed_hosts" \
    --setenv=HOME_AGENTS_MCP_PORT="$mcp_port" \
    --setenv=HOME_AGENTS_CLIENT_LABEL=lan-mcp \
    "$mcp/bin/home-agents-mcp-adapter" || return 1

  local attempt
  for attempt in {1..20}; do
    : "$attempt"
    if curl -fsS --connect-timeout 1 --max-time 2 "http://127.0.0.1:$api_port/healthz" >/dev/null 2>&1 \
      && curl -fsS --connect-timeout 1 --max-time 2 -H "Host: $first_host" "http://127.0.0.1:$mcp_port/healthz" >/dev/null 2>&1; then
      return 0
    fi
    sleep 0.5
  done
  return 1
}

if ! start_services; then
  echo "LAN services failed to start; rolling back only after both units stop." >&2
  systemctl status home-agents-api-lan.service home-agents-mcp-lan.service --no-pager >&2 || true
  if ! stop_services; then
    echo "refusing to remove firewall rules while an home-agents LAN unit is not confirmed stopped" >&2
    exit 1
  fi
  clear_firewall
  exit 1
fi

echo "API: http://127.0.0.1:$api_port"
echo "MCP: http://0.0.0.0:$mcp_port/mcp"
echo "Cleanup: bash scripts/install-lan-services.sh --cleanup"
