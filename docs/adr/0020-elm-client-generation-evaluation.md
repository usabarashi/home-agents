# ADR-0020: Elm client generation evaluation

- Status: **Rejected** (not adopted; evaluation recorded in ADR-0027)
- Date: 2026-12-11
- Source: Implementation plan M6, work item 1
- Deciders: User (on acceptance)

> This ADR records an evaluation of generated Elm clients. It does not adopt
> `servant-elm`, change the API contract, or migrate the web client.

## Context

The implementation plan asks for Elm types and decoders generated from the
Servant API so that `web/src/Api.elm` does not duplicate the backend contract.
The current web client is hand-written and validates its decoders against wire
fixtures in `web/tests/ApiTest.elm`.

## Evaluation

A local spike used `servant-elm` 0.7.3 and `elm-bridge` 0.8.6 with the API's
representative logs endpoint and types modelled on `LogEntry` and
`LogsResponse`.

A generated module for simplified record types compiled after adding the
`bartavelle/json-helpers` package, which exposes the `Json.Helpers` module. The
same generator was then run with types modelled on the API's `LogEntry` and
`LogsResponse`. That output was inspected, but not compiled or decoded against
a fixture; the findings below are from generated source inspection.

The actual logs response has this shape:

```json
{
  "entries": [
    {
      "seq": 1,
      "ts": "2026-12-11T00:00:00Z",
      "stream": "agent",
      "level": "info",
      "message": "started"
    }
  ],
  "next_cursor": "1"
}
```

The generated decoder instead expects:

- `logsEntries` and `logsNextCursor` at the top level, and `logSeq`, `logTs`,
  `logStream`, `logLevel`, and `logMessage` on each entry. These come from the
  Haskell record field names, not the API's `ToJSON` field names.
- A `Posix` timestamp decoded by `jsonDecPosix`; the generated module does not
  define that decoder, and the API sends an ISO-8601 string.
- Sum-type constructors such as `AgentStream` and `InfoLevel`, decoded with
  `decodeSumUnaries`; the API sends `agent` and `info`.

The generated HTTP functions use `Http.expectJson`. Non-success statuses are
available as `Http.BadStatus Int`, so an adapter could apply the client's
status mapping. The existing handler consumes `Http.Response String`, not
`Http.Error`, so the adapter must also map `Http.BadBody` to
`InvalidResponse` to preserve the current decode-failure behavior.

Generation used `elm-bridge`'s generic representation, not the API types'
custom `ToJSON` and `FromJSON` instances. The generated module also requires
the additional `Json.Helpers` module.

A local Cabal build of `servant-elm` 0.7.3 succeeded. That does not establish
that the repository's pinned Nix build can provide it: `servant-elm` is not in
the backend package dependencies or dev shell, so a reproducible build would
need to add it and its transitive dependencies. The generated module also needs
the separate `bartavelle/json-helpers` Elm package.

## Recommendation

Do not adopt `servant-elm` as the web client generator at this point. Keep the
hand-written client and its decoder tests. Revisit generation only if one of
these becomes available:

- a schema-first API definition with a generated Elm contract;
- a custom generator that applies the API's field, timestamp, enum, and error
  mappings and is integrated into the reproducible build;
- generated decoders that pass the existing wire-fixture tests, with the current
  HTTP and error layer retained.

## Alternatives

| Alternative | Trade-off |
| --- | --- |
| Adopt `servant-elm` and customise every derived type | Reproduces the contract only with per-type options; still generates an HTTP layer that does not match the client's error handling |
| Use generated decoders only | Avoids duplicate decoders, but still needs contract-specific options and an extra Elm dependency; endpoint definitions remain hand-written |
| Write a custom generator from the Haskell API types | Can preserve the contract, but needs `Generic` instances or a separate schema, plus build and drift checks |
| Keep the hand-written client | Duplicates the contract, but keeps the tested error and proxy boundaries and adds no build dependency |

## Consequences

- The client continues to be checked by `web/tests/ApiTest.elm` rather than by
  generated code.
- Backend and web changes that alter JSON fields, timestamps, enum strings, or
  status handling must update both sides and their tests.
- No new runtime or build dependency is added to the production API.
- The M6 work item is evaluated but not yet satisfied by generated code.

## Open questions

- Is a schema-first API contract acceptable, or should the Servant types remain
  the source of truth?
- Should a future generator produce only decoders, or the complete client?
- How should generated output be checked for drift in CI?

## References

- `docs/implementation-plan.md`, M6 work item 1
- `web/src/Api.elm`
- `web/tests/ApiTest.elm`
- `backend/src/HomeAgents/API.hs`
- `backend/src/HomeAgents/Types.hs`

## Status note

The evaluation remains valid, but adopting generated Elm clients for the current scope is rejected (ADR-0027). This is not a rejection of the evaluation work.
