# home-agents-api

`default.nix` is generated from `home-agents-api.cabal` by `cabal2nix`. Regenerate it from the repository root after changing dependencies:

```sh
(
  tmp="$(mktemp backend/default.nix.XXXXXX)"
  if nix develop --command bash -c 'cd backend && cabal2nix .' > "$tmp" && chmod 0644 "$tmp"; then
    mv "$tmp" backend/default.nix || { rm -f "$tmp"; exit 1; }
  else
    rm -f "$tmp"
    exit 1
  fi
)
```

The temporary file keeps the existing `default.nix` intact if generation fails.
