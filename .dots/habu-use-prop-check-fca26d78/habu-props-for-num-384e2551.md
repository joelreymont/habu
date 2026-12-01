---
title: Properties for number text and JSON numbers
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:13:25.341406+01:00"
---

Problem: F64-TEXT round trips skip spellings of one value; JSON NUMBER-COMPARE/VALUE= never compare digits across a point (json/equal.f:159-165) or order negatives by digits (:173, :191); JSON READ-REPEAT (json/read.f:1924) sees no non-ASCII, escapes, NUL or surrogate pairs; json-pointer never uses a 2+ digit index (pointer.f:84-93) or ~01 (:62-66); float32 NARROW (float32.f:20-44) is only tested where it is exact; json-write's generator never draws 3- or 4-byte characters, DEL, keys or split parts. Acceptance: properties for each against an oracle sharing no code with it (other spellings of one value, a pairwise key scan, Python-checked rounding of ties). Depends: habu-parse-every-decimal-0d682624.
