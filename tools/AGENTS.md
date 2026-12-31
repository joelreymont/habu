# tools — commands, build drivers, checks

Every tool is a checked Habu run, `bin/hb --load tools/<name>.f -- <args>`,
unless its header gives another form.
`<name>.f` is the command; `<name>-main.f` is the entry where `<name>.f` is
also a library; `-core.f` and `-lib.f` hold what tests and other tools reuse;
`-test.f` is its focused test.

- Builds: `hb-build.f` (hb under `--engine`, applications, Wasm modules under
  `--target wasm`).
- Recovery: `seed-main.f` (`docs/bootstrap.md` "Recovery").
- Convergence: `chain-run-build.f`.
- Profiling: `build-profile.f` (hb's build, or a program's, under the sampling
  profiler), `perf-map.f` (names the engine's words in `perf script` output),
  `tier0-profile.f` (tier-0 compile time per definition, then a sampling
  profile), `sparql-profile.f` (instructions, CPU time and peak arena bytes of
  `SPARQL:PARSE` and `SPARQL:COMPILE` per query of a corpus, and the comparison
  of two such reports), `sparql-corpus.f` (the SPARQL corpus compiled into
  one JSONL set, and what a tree changes against such a set on a server),
  `memory-report.f` (the file `hb --memory-profile FILE` wrote, by
  allocating word and by table), `hot-words.f` (the engine's hot-word list,
  `src/habu/hot-words.txt`, from `build-profile.f` reports).
- Checks: `check.f`, `lsp.f` and `lsp-*.f`.
- Inspection: `engine-size.f`, `imagedisasm.f`, `code-dump.f`; `locate.f`
  (each definition of a word, with the comment above it and the lines after
  it) and `where.f` (its definition lines and every line using it), both
  `-- NAME` or `-- PKG:NAME`.
- `unicode/` generates and verifies the generated `src/lib/unicode/*-data.f`
  tables.
- `encoding/` and `html/` generate the tables of `src/lib/encoding/` and
  `src/lib/html/` from the pinned files of `data/`.
