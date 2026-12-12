# Tender document property-testing spike (draft)

This branch is **not a completed native Office generator**. It introduces a Habu `PROP` generator scaffold with deterministic draws, replay and shrinking. It has not been executed with `bin/hb` in this environment.

## Verified Habu capability

`src/lib/property.f` implements `PROP:RND%`, `PROP:BETWEEN`, `PROP:MORE?`, `PROP:CHECK`, deterministic seeds, replay, and shrinking. See `test/prop-test.f` for the established calling convention.

## Work required before merge

1. Replace the abstract semantic oracle with a structured case value: ordered requirements, response destinations, layout features, source addresses and expected fill outcomes.
2. Materialize the case into actual DOCX/XLSX using Zen's existing Office writer (and PDF using the existing PDF generator where supported). Avoid creating another OOXML engine.
3. Use Zen's Office reader to distill the generated files to `zen-document-3`; check preservation of the semantic oracle.
4. Render, run vision inference, ground locations to Zen's original source addresses, stage edits, and verify by reopening.
5. Record and shrink any failing seed and persist the minimized document.
6. Test merged cells, nested tables, floating boxes, hidden sheets, formulas, protected controls, and unsupported content separately.
7. Compare Terra efforts low/medium/high and Astra minimum supported effort as verifier, using confirmed API IDs and human ground truth.

The previous Python-generated corpus is separate: six DOCX and three XLSX with 38 known questions. Those fixtures passed integrity checks, not native Habu/Zen roundtrip or live model inference.

## Execution

From the Habu repository root:

```sh
bin/hb --load test/tender-document-prop.f
```

**Do not merge until the native checker and property tests pass.**
