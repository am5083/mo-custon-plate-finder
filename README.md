# mo-plate-finder

Check Missouri DOR personalized license plate availability from the command line.

Queries the public availability form at `https://sa.dor.mo.gov/mv/plates4u/available.aspx`. Reuses one HTTP session across candidates, rate-limits with jitter, and optionally caches results in SQLite so interrupted scans can resume.

## Build

Requires OPAM and OCaml (5.x recommended for Eio).

```
opam install . --deps-only
dune build
```

The built binary lands at `_build/default/bin/main.exe`. Install with `dune install` or alias it as `mo-plate-finder`.

## Subcommands

### `check` — single plate

```
mo-plate-finder check DAVE
mo-plate-finder check DAVE --json --cache plates.sqlite
```

### `generate` — produce candidates from a seed (no network)

```
mo-plate-finder generate DAVE
mo-plate-finder generate DAVE --strategies leet,homophone --max-length 6
```

Strategies: `leet`, `homophone`, `vowel-drop`, `truncate`, `drop-any`, `double`, `swap`, `reverse`, `pad`, `suffix-alpha`, `prefix-alpha`, `suffix-digits2`, `insert-alpha`.

### `scan` — many plates

Sources are mutually exclusive:

```
# from a seed (uses --strategies)
mo-plate-finder scan DAVE --cache plates.sqlite

# from a numeric range, zero-padded
mo-plate-finder scan --range 0-9999 --pad 4 \
    --cache plates.sqlite --progress scan.ndjson --json

# from a file or stdin (one plate per line; '#' comments allowed)
cat plates.txt | mo-plate-finder scan --list -
```

## Common options

| Flag | Purpose |
| --- | --- |
| `--plate-type` | Plate type ID (default `8`, Regular Personalized) |
| `--vehicle-type` | Vehicle type ID (default `82`, Passenger) |
| `--rate-delay MS` | Min delay between requests (default `750`) |
| `--jitter MS` | Random extra delay `[0, MS]` (default `250`) |
| `--cache PATH` | SQLite cache path; enables resuming |
| `--ttl SEC` | Cache TTL (default `3600`) |
| `--json` | NDJSON output (one object per line, plus a final summary) |
| `--progress PATH` | Append-only NDJSON progress file (`tail -f`-friendly) |
| `--refresh-every N` | Full session reset every N checks |
| `--max-retries N` | Per-plate retries on HTTP/parse failure |

## Notes

The DOR site sits behind Imperva. Sustained sub-500ms cadence reliably trips the bot wall — the defaults (`750ms` + up to `250ms` jitter, periodic session refresh) are tuned to avoid that. Lower them at your own risk.

Output legend in text mode: `[AVAILABLE]`, `[ taken  ]`, `[unknown ]`, `[ ERROR ]`. JSON mode emits `available: true|false|null` plus the raw `message` from the site.
