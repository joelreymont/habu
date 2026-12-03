---
title: "Type a file's top level in check.f"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:37:11.185292+01:00"
---

Problem: tools/check.f --verify-only answers rc 0 for top levels the loader rejects through its typed top row (src/core/top-row.f CHECK:TOP-LEVEL, anchored on the live depth): '3 4 +' and '1 2 drop' (E-EVAL-RESIDUE), 'drop' (E-INPUT-UNDERFLOW), 's" a" 1 + drop' (E-MISMATCH). The verifier resolves top-level tokens by name only (src/habu/verify-source.f TOP-TOKEN skips numbers) and never drives the top row. Acceptance: --verify-only gives the loader's record and rc 70 for each, while every file the suite and the consumers load keeps its verdict. Depends: none. Claim: unassigned.
