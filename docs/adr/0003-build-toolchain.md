# ADR-0003: Build and toolchain

- Status: **Accepted** (scope: ADR-0027)
- Date: 2026-11-30
- Source: Implementation brief sections 6, 8.2, and 9 (pre-holiday and phases a/b)
- Deciders: User (on acceptance)

> Whether to use `haskell.nix` or nixpkgs `haskellPackages` is undecided. This ADR offers a temporary choice so phase (a) can start. It is not a decision.

## Context

- The HTTP API is Haskell with Servant. Haskell builds are slow and affect development speed during the holiday.
- The repository is a Nix flake written with an infrastructure-as-code mindset.
- The NixOS module must build on macOS (aarch64) and on the server, which may be x86_64.
- The MCP adapter is TypeScript (proposal), so Node.js is required.
- The web UI is Elm (phase f). `servant-elm` may generate types.
- The brief says either `haskell.nix` or nixpkgs `haskellPackages` is acceptable and that selection is a detail.

## Confirmed constraints

- Use a flake.
- The NixOS module must build for both aarch64 and x86_64.
- The default LLM is `opencode-go/deepseek-v4.1-flash`, independent of the build system.
- Never put secrets in the flake or the Nix store.

## Proposal

### 1. Temporary choice for phase (a)

- Use nixpkgs `haskellPackages` with `cabal-install` and `ghc` in the devShell.
- Reasons:
  - No additional flake input (`haskell.nix`), so evaluation and fetching are lighter.
  - Phase (a) is expected to need only Servant, Aeson, Warp, Hspec, and other dependencies well served by nixpkgs.
  - Integration with `nixosTest` and the NixOS module is simpler.
- Risks:
  - If a specific Hackage version is required, nixpkgs may not provide it. In that case, use `haskellPackages.override` or reconsider `haskell.nix`.
  - The GHC version follows nixpkgs. Reproducibility comes from `flake.lock`.

### 2. Alternative: `haskell.nix`

- Pros: Fine-grained Hackage pinning, Cabal-plan fidelity, known cross-compilation support.
- Cons: Extra flake input and evaluation cost. May require IFD or build-time tuning. More knowledge needed to integrate with the NixOS module.
- Proposed switch criteria:
  - A required library cannot be built with nixpkgs' GHC.
  - Dependency pinning becomes a reproducibility requirement.
  - Cross-building from aarch64 macOS to x86_64 Linux becomes routine.

### 3. Flake outputs (target)

The current flake provides only `devShells` and `formatter`. The following is the target output shape; `packages`, `nixosModules`, and `checks` are added in M1/M2.

```nix
{
  devShells.<system>.default = ...;
  packages.<system>.home-agents-api = ...;
  nixosModules.default = ...;
  checks.<system> = ...;
  formatter.<system> = ...;
}
```

- Target `aarch64-darwin`, `aarch64-linux`, and `x86_64-linux`.
- Evaluate `nixosTest` only on Linux (for example with `lib.optionalAttrs`).
- Proposal: package the Haskell API with `callCabal2nix` first. Split out overrides if dependencies require them.
- The MCP adapter can use `buildNpmPackage` or, during phase (a), `nodejs_22` plus `npm ci`. Not confirmed.

### 4. Caching

- A binary cache such as Cachix makes Haskell builds much faster during the holiday (brief recommendation, not required).
- Never commit cache credentials. Configure them in the user's environment.
- Caching does not affect correctness. Whether to add CI is undecided.

### 5. TypeScript and Node.js

- Put Node.js 22 in the devShell.
- Commit `package-lock.json` and use `npm ci`.
- Pin the MCP SDK version; its API changes often. Rely on the lock file, not a semver range.
- Proposal: use the built-in Node.js test runner (`node --test`) first. Do not require an additional test framework.
- Build with `tsc`. No bundler is needed in phase (a).

### 6. Elm (phase f)

- Proposal: add `elmPackages` to the devShell.
- Check the availability and version compatibility of `servant-elm` before M6. If it is unavailable, either hand-write the Elm types with tests or pin `servant-elm` from Hackage. Not confirmed.
- Decide how the NixOS module serves Elm build artifacts in M6.

### 7. Architectures

- The flake explicitly lists `aarch64-darwin`, `aarch64-linux`, and `x86_64-linux`.
- Do not use `builtins.currentSystem`.
- The NixOS module takes `pkgs` and must not depend on a fixed `pkgs.system`.
- Decide cross-building versus building on the server together with the phase (c) deployment method. Not confirmed.

## Alternatives

- Start with `haskell.nix`. More reproducible, but slower to get phase (a) running.
- Develop with GHCup and cabal on the Mac and use Nix only for the NixOS module. This violates the brief's "repository is a Nix flake" constraint.
- Build TypeScript with Nix. Overkill for phase (a); add it in M2 or later if needed.

## Consequences

- The GHC version follows nixpkgs, so updating `flake.lock` can be a breaking change. Update it in small PRs.
- If dependencies outgrow nixpkgs, mark ADR-0003 `Superseded` and move to `haskell.nix`. Migration cost is low while the project is still in M1.
- Without caching, the first build is slow. Record measured times in PR validation notes.

## Open questions

1. Start with `haskellPackages`, or use `haskell.nix` from the beginning?
2. Pin the GHC version, or follow nixpkgs?
3. Set up Cachix? If so, what cache name and operation?
4. From which phase should the MCP adapter be built with Nix?
5. How is `servant-elm` obtained, and which version?
6. Build on the server, cross-build from the Mac, or use a remote builder?

## References

- Implementation brief sections 6, 7, and 9
- `flake.nix` (current devShell)
- ADR-0004 (resource defaults)

## Acceptance scope (ADR-0027)

Accepted as the current build toolchain: nixpkgs `haskellPackages` is used. `haskell.nix` remains evaluated but not adopted.
