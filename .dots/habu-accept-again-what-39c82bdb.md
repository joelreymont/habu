---
title: Accept again what gated OPTIONALs rejected
status: active
priority: 2
issue-type: task
created-at: "2026-12-09T10:28:50.589151+01:00"
---

Problem: ddecb050 (gated OPTIONALs) lowered four emit-test floors (src/lib/sparql/emit-test.f HEAVY-FAMILY): empty branches 1569 to 1568 (a plan field 'again' that lives through the compile), shared-optionals and met again guarded 168 to 126, opt-nested-spread 48 to 47 (MOST counts the gated derived table's alias), so queries master accepted before it are rejected (reported by carl, 2026-12-09). Acceptance: the four floors restored with emit-test 'test: ok', no lasting field, w3c unchanged, lane 2's gains kept. Depends: none. Claim: agent=phil workspace=.jj-ws.noindex/ub2fix.
