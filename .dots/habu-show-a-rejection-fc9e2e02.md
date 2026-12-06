---
title: "Show a rejection's expected effect as its binds made it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-05T21:28:59.097817+01:00"
---

Problem: a rejection at a word with type variables shows the word's declared effect as expected, because the failed unify takes back the binds it made before the failing pair: a mismatch at `!` reads '`!` takes a ^a' even though the ^a pair is unified first (src/core/checker.f U-ROW-DESCEND), so a was known. Acceptance: the expected line shows the effect with the binds made before the failing pair, lettered in the same line count as the found line; a test holds such a rejection at `!`; every rejection test passes, its expected strings updated where they change. Depends: none. Claim: unassigned.
