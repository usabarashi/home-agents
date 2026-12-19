# ADR-0008: Task egress isolation

- Status: **Proposed (unconfirmed)**
- Date: 2026-12-07
- Source: Implementation brief sections 5.4, 5.6, 8.2, and 9 (d)
- Deciders: User (on acceptance)

> The network implementation and credential-injection mechanism are infrastructure-owned and undecided. This record defines the application's security requirements and the tests the infrastructure deployment must satisfy.

## Context

Task containers are disposable and must not receive model API keys, GitHub tokens, or other upstream credentials. With the nspawn runner, the application runs Pi and its tools inside a container with restricted networking; the deployment must ensure that only approved destinations are reachable and that credentials are injected outside the container. The local runner runs Pi on the host with host authentication and is limited to trusted local repositories; it does not provide this boundary.

The application itself does not choose the proxy product, install a certificate authority, or configure host networking. Those are infrastructure responsibilities. The application owns the behavior that makes the boundary testable: no secret is passed to the task, and a connection that bypasses the egress control must fail.

## Requirements

- No proxy-held or upstream credential may exist in the container, its environment, its filesystem, or task-visible logs.
- Only permitted destinations are reachable.
- The egress path supplies upstream authentication.
- Enforcement is network-level: a connection that actually bypasses the egress control must fail.
- Omitting proxy environment variables is not proof of bypass when transparent interception is in use.
- The container must not gain host credentials merely because it can reach the egress path.
- Tests must run without real LLM or GitHub credentials.

## Infrastructure contract

The infrastructure deployment selects the proxy or network policy and provides:

- an allowlist of destinations;
- a credential store outside the container and Nix store;
- a proxy CA or equivalent trust mechanism when TLS interception is used;
- a network path that rejects direct upstream connections;
- a same-host path policy if credentials are scoped per API path.

The application's MCP/HTTP processes do not need to know which product implements the boundary.

## Required tests (proposal)

- An allowed HTTPS destination succeeds through the egress path.
- The expected synthetic credential reaches an approved API path, while an out-of-scope path on the same host does not.
- A connection that actually bypasses the egress control fails.
- An unlisted destination is rejected even when addressed by IP.
- A redirect to an unlisted host is rejected.
- No proxy-held or upstream credential exists in the container filesystem, environment, or task-visible logs.
- Removing the egress control makes the allowed destination unreachable.
- The egress control does not forward its credentials to an unlisted host.
- A task cannot establish a direct upstream connection by ignoring or overriding proxy settings.

## Open questions

1. Which infrastructure component enforces the allowlist and credential injection?
2. Can the required clients use explicit proxy settings, or is transparent interception required?
3. Which concrete hosts and paths belong in the initial allowlist?
4. Where are credentials stored and rotated?
5. Is TLS interception acceptable, and how is the proxy CA trusted in the task rootfs?
6. Are streaming or WebSocket responses required?

## Consequences

- A TLS-intercepting proxy adds a CA and certificate-trust configuration to every task image.
- Transparent interception is required only when clients that ignore proxy settings must still traverse the egress path; blocking direct connections while allowing only the egress path can satisfy the bypass requirement without interception.
- The allowlist, credential store, and CA rotation are operational dependencies of the deployment.

## References

- ADR-0004 (GitHub token and resource defaults)
- ADR-0006 (container launch method and `privateNetwork`)
