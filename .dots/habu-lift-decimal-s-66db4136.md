---
title: "Lift DECIMAL's digit limits"
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T06:40:40.076966+01:00"
---

Problem: src/lib/decimal.f:229 caps a number at 131,072 whole digits and 16,383 decimals, copied from PostgreSQL (carl /tmp/carl-jerry-1224.md item 3; Joel 2026-12-24 via norbert: "remove all caps. ask if in doubt"). A bound is needed only where a few bytes ask for a huge result (1e1000000000); DECIMAL:MUL of two 131,072-digit numbers takes 1.8 s before it refuses. Acceptance: no digit-count limit on a number a program holds; untrusted text that asks for a result far larger than itself is refused by a rule stated beside the parse; Joel asked before any bound is introduced. Depends: none. Claim: unassigned.
