---
title: "Show a rejection's expected effect as its binds made it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-05T21:28:59.097817+01:00"
blocks:
  - habu-check-a-kept-925664da
---

Problem: a rejection at a word with type variables shows the word's declared effect as expected, because the failed unify takes back the binds it made before the failing pair: storing [: drop drop 5 ;] into a cell of [ R [ R -- R ] -- R ] shows 'expected: a ^a' beside 'found: [ b c -- n ] ^[ A [ A -- A ] -- A ]' (CS-K137 in test/checker-soundness-suite.f once dot habu-check-a-kept-925664da lands), and master's mismatch at ! reads '`!` takes a ^a'; the ^a pair is unified first (src/core/checker.f U-ROW-DESCEND), so a was known. Acceptance: the expected line shows the effect with the binds made before the failing pair (K137: 'expected: [ A [ A -- A ] -- A ] ^[ A [ A -- A ] -- A ]'), lettered in the same line count as the found line; every rejection test passes, its expected strings updated where they change. Depends: habu-check-a-kept-925664da. Claim: unassigned.
