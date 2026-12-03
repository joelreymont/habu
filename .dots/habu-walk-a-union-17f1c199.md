---
title: "Walk a union chain's arms once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T22:08:28.568464+01:00"
---

Problem: EXACT-ARMS? (src/lib/sparql/emit-union.f, through PART-READ? and BRANCHES-READ?) walks the whole union chain on each call, and a group's compile reaches it 3 to 7 times (FOLD-HEADS, UNION-START, UNION-COLUMNS, DISTRIBUTABLE?, UNION-STEP, UNION-SQL), so a chain of n lone multi-source triple groups costs about n squared chain steps: PART-READ? runs inside each group's compile, before the union item exists to hold the answer. Acceptance: each union chain's arms answer is computed once per chain and read thereafter; the compile time of a 16,384-character chain of lone groups is measured before and after. Depends: none. Claim: unassigned.
