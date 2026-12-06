---
title: Show binds when a multi-cell value sits above the failing pair
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T22:24:12.426739+01:00"
---

Problem: src/core/checker.f U-ROW (:6046-6047) sets -1 CUR-UPOS when it splits a multi-cell value into cells, so STEP-NOTE starts no later step and STEP-MARK stays at the layout's row pair: a call rejection whose stack holds a multi-cell value above the failing pair shows none of the binds made before it (repro: STRUCTURE p2<a> FIELD x a FIELD y n ;STRUCTURE defer MK2 ( -- p2<n> ) defer F2 ( a p2<a> -- ) : X ( -- ) s" hi" MK2 F2 ; prints expected: a p2<a>; with ^p2<n> it prints expected: n ^p2<n>). Acceptance: the repro's expected line shows the binds made before the failing pair, every hidden cell of one value in one step; a test in test/load-reject-diag-test.f holds it. Depends: none. Claim: unassigned.
