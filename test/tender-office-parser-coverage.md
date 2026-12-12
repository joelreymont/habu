# Native Office fixture coverage

The corpus has two jobs. The baseline enumerates all 48 original cases per
format. The separate generators vary document structure with recorded seeds
and unique paths. Their manifests are expectations from the fixture model;
the Python checks independently read actual ZIP parts and XML. The workflow
runs both generators twice and compares the results byte for byte.

A feature counts as **parser-verified** when a real Zen read checks the
expected semantic result, source address or gap/rejection. Emitting the
right XML is useful but does not meet that bar. Each supported feature
needs a small, deterministic witness; representative valid combinations
then belong in the seeded campaign. Variants that preserve only unused
bytes or report unsupported content have separate preservation/gap
expectations. This does not aim to generate every document or every
possible combination of otherwise independent features.

Answer placement is a separate Tender behavior: the source pack may specify
a different document/portal, authorize an insertion, or leave the target
ambiguous. A manifest with known coordinates only proves physical
extraction/editing, not that Tender chose an authorized output route.

## Counting coverage against the reader

In Zen `97cc47e47`, `docx.f` names 36 Word elements directly in
`D-START`; `xlsx.f` names 20 worksheet entries in
`X-SHEET-CHILD-BASE` and seven explicit cell encodings in `X-TYPE`.
These are dispatch counts, not exhaustive totals. They include ignored
and error/gap cases, and do not count nested branch cases, such as
simple/complex/legacy Word fields or master/child/cached Excel formulas.
The first randomized corpus emits only seven of the Word dispatch names
and one worksheet dispatch name (`sheetData`), despite exercising all
seven Excel types. Counts of corpus files never substitute for coverage.

For each added branch, show the canonical feature in its generated
package and prove the expected public parser result. Use a small,
hand-auditable model first, then mix valid combinations with fixed seeds.
Keep an explicit missing/skip/gap entry instead of silently counting
preserved or ignored XML as an understood feature.

## DOCX unparser: parser coverage

The fixture model describes logical question/slot pairs and their physical
carrier. The current renderer writes DOCX and separately writes the expected
coordinates/text. The independent runner reads the ZIP and XML rather than
trusting counters alone, and the Zen library extracts and edits by those
coordinates. This is a first grammar slice, not an inverse of arbitrary Word
or every parser branch. A construct that Zen preserves but projects as a gap
has a gap/preservation oracle, not an editable text oracle.

Zen source tested: `joelreymont/zen@97cc47e47` (published Habu v1.3.0).

| Feature family | Actual parser path | First slice / next generator model |
|---|---|---|
| Package and main story | `OPC:MAIN`, `DOCUMENT:OPEN-OFFICE-PACKAGE` → `OFFICE-SCAN`, `D-SCAN`; `D-WORD-URI?` for the Word namespace | Transitional main story and package relationship done. Add strict namespace, nonstandard main-story paths and package rejection cases. |
| Paragraph text and runs | `D-PARA-STEP`, `D-PARA-ADDRESS`, `D-RUN-START`/`D-RUN-END`, `D-TEXT`, `D-START` | Body and table paragraphs, decorated `rPr`, 1–4 runs, XML escapes, UTF-8 and whitespace-at-run-bounds checked. Not independent checks of the semantics of bold, italic, underline. Next: typed text tokens for tab, line versus layout break, hard/soft hyphen, symbol and hyperlink; verify original and rendered Unicode. |
| Tables and cell paragraph ownership | `D-START-TABLE`, `D-START-ROW`, `D-START-CELL`, `D-CELL-ADDRESS`, `D-CELL-TEXT-WALK`; `D-SPAN-ATTR`, `D-MERGE-ATTR` | Done: mixed body/adjacent or reversed cell targets, extra paragraphs and decoy cells, repeated tables. Next: multi-row, nested tables, gridBefore/After, gridSpan, vMerge, hidden rows; hMerge is a gap according to the current parser. |
| Visibility, tracked changes, paragraph joining | `OFFICE:WORD-SKIPPED?`, `OFFICE:RUN-HIDDEN?`, `D-RUNS-ON` and `PARA-MACHINE` | Not covered. Use explicit visible/hidden/skipped tokens and per-profile address maps; verify host origin and the attached span when two physical p nodes project into one. |
| Numbering, style, spacing, shading, line metrics | `word-structure.f`: `PARA-NUMBERED?`, `TABLE-STYLE`, `WORD-CELL-FILL`, `RUN-SHADING$`; `word-lines.f` | Nontrivial styles/numbering/appearance not covered; generate styles, numbering and section parts, retain normalized layout as a separate oracle from source coordinates. |
| Interactive/control runs | `D-OPEN-CONTROL`/`D-SDT-START`, `D-FIELD-SIMPLE`, `D-FIELD-MARK`, `FIELD-MACHINE`; `edit-control.f` | Not covered. Model display value vs control ID/value, nested controls, simple and begin/separate/end fields, legacy and modern checkbox/choice/text cases; dispatch to semantic editor targets, not plain text replacements. |
| Stories and references | `D-REF-CHECK`, `D-NOTE-CHECK`, `D-START-NOTE`, `D-NOTE-PREFIX`, `D-ANCHOR-NOTE` | Not covered. Generate a small deterministic relationship graph for headers, footers, numbered foot/endnotes and comments, verify resolved owner/story and note anchor or missing-target gap. |
| Alternate branches, text boxes and drawings | `D-BODY-BRANCH`, `D-BOX-START`, `D-BLIP`, `D-IMAGEDATA`, `D-ANCHOR-MEDIA`, `D-OBJECT-START`, `D-ALT-START`; `omml.f` | Not covered. Model Choice/Fallback with two profile oracles, actual payload and source ownership for picture/object/chunk/MMath, and distinguish readable projection from retained or gap behavior. Chart handling through this DOCX reader can be a drawing gap. |

Keep renderer choice data and profile labels in the fixture model; don't
grow a random XML grammar. For complex families, add deterministic
feature-isolating fixtures first, then include that family in mixed seeded
campaigns. Negative cases should assert a precise parser/projector rejection or
gap; an edit mutating a different coordinate, a lost run and a text-equivalent
structural collapse already exercise the first slice's independent oracle.

## XLSX parser-to-generator inventory

This first unparser slice separates data choices (`SHEETS`, `PAIRS`,
`ROW#`, encodings and presence flags from a bounded shape draw) from XML/ZIP
writing. The semantic model also feeds a coordinate manifest. A separate
Python checker reads actual package relationships and OOXML and checks that
manifest; it does not infer coverage from the generator's choices alone.
These fixtures exercise physical XLSX structure. A Zen round trip is a
separate acceptance check and must inspect the Zen-returned values.

| Zen reader family | First native slice | Still needed for parser-driven coverage |
| --- | --- | --- |
| `xlsx.f`: `X-WORKBOOK-SCAN`, `X-SHEET-ITEM`, `X-SHEET-PARTS`, `X-LOAD-SHEETS` | 1–3 named worksheets, actual sheet XML members, workbook relationships, independent relationship resolution and part check | Non-default package and sheet target forms, visible/hidden/veryHidden, non-worksheet part kinds and unsupported relationships; verify worksheet ordering and policies |
| `X-SHEET-DATA`, `X-ROW-AT`, `X-CELL-AT`, `X-CELL-COORD` | Shifted/sparse explicit row coordinates, independently varying question/slot columns and gaps | Implicit/default coordinates, multi-letter column boundaries, controlled malformed or duplicate coordinates, hidden rows/columns and empty ranges |
| `X-TYPE`, `X-CELL-VALUE`, `X-CELL-FINISH`; value getters in `xlsx-values.f` | Shared and inline question/slot values, default and explicit number, `str` cached text, `b` both values, `e`, ISO `d`, no-value blank, separate formula/cache witnesses | Invalid lexicals as rejection cases, rich value metadata bypass, numeric-style-derived dates and date1904, precision/style/display cases, source range and flags in Zen output |
| `X-SHARED-TEXT`, `X-SHARED-ITEM`, `X-SHARED@`; edit/redact helpers in `xlsx-shared.f` | Simple shared and inline strings intermixed at cell level, escaped characters | Rich runs, whitespace/preservation and OOXML escapes; deliberately shared indices across consumers and sheets to test edits not altering untargeted peers, scoped shared-string redaction and encoding |
| `X-FORMULA-ELEMENT`, `X-SHARED-FORMULA`, `X-SHIFT-FORMULA` | Ordinary neighboring formulas with cached numeric value; evidenced as formula cells rather than text | Shared formula master and children (including shifted relative references), array/ref metadata, cached text/bool/error formulas, no-cache cases and parser rejection when `si` is missing |
| `X-STYLES-SCAN`, `X-LOAD-THEME` and `X-SHEET-CHILD-BASE` | Not generated | Style table, custom number formats and precedence, fonts/fills/borders/theme, dimensions and column geometry, merges, row/column visibility, protection/open ranges, worksheet print/display branch behavior |
| `X-VALIDATIONS`, `X-VALID-FORMULA`, `X-DEFINED-NAMES`, `xlsx-choices.f` | Not generated | Legacy and x14 validations; literal, quoted, same/remote-sheet ranges, scoped defined names, supported INDIRECT resolution and unresolvable source witness |
| `X-SHEET-ALTERNATE`, `X-READ-CONTROL`, `X-LOAD-SHEET-OBJECTS`, draw/VML/comments/threaded/link/rich branches | Not generated | MCE choice/fallback and unsupported gap; controls, headers/footers, drawings and media, VML, legacy and threaded comments with persons, links, metadata/rich values; verify feature-specific projection or intended preservation/diagnostic |
| Public `SCAN-XLSX-PACKAGE` and `xlsx-values.f` inventory | Package fixture available for round-trip consumer | For each new family, set an expected public event/type/range or explicit reject/gap in the oracle. Do not equate presence of XML with branch coverage. |

Preferred next slices: shared-formula and rich/shared-text isolation first,
then style/date and validation choices, then object/relationship variants.
Hand-author a minimal witness for each branch and put generated combinations
behind it; use prerequisite-aware combinations (for example, a shared-formula
child needs its matching master). For costly features, do not cross-product
all branches: require per-branch witnesses and use bounded pairwise mixtures.
Test XML layout fingerprints separately from semantic content and round-trip
behavior.
