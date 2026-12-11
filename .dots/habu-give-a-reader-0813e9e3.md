---
title: "Give a reader its subject's variable number once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T17:01:00.416785+01:00"
---

Problem: FIND-ROW (src/lib/sparql/emit-triple.f) calls VARIABLE-NUMBER on the reader's subject on every call: 557, 487, 382 and 35 PART@ calls (10.3, 10.2, 15.9, 7.0 per distinct) on q1388, q1274, q347, q953; READS-ROW? (emit-fold.f:1531) compares a row's node with SAME-NODE? where the row holds its number (hunt rd2, /tmp/carl-rd2). Acceptance: the reader's subject number read once per reader, READS-ROW? compares numbers; those counts at most 1.1 per distinct; statements identical; no case's instructions up. Depends: none.
