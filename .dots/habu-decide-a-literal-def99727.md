---
title: Decide a literal against an IRI while compiling
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T16:42:50.123131+01:00"
---

Problem: a comparison of a literal-only shape with an IRI-only shape is not settled while compiling (deq decides only pairs of IRI shapes): R1-2, once its union slot is split (dot habu-read-a-union-e31ee633), writes `sparql.equal(f.number_term(t1.v1_1), f.term(t4.v4))` for `!=` (hunt ush, /tmp/carl-ush/corpus-diff.txt), though a number and an IRI are never the same term. Acceptance: = and != (and sameTerm) between a part whose shape holds only literals and one whose shape holds only IRIs compile to their constant answer under the parts' null tests; R1-2 writes no sparql.equal; answers equal; no corpus statement slower. Depends: habu-read-a-union-e31ee633.
