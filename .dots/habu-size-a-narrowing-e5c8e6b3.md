---
title: "Size a narrowing's fixes by what it fixes"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T23:16:17.293254+01:00"
---

Problem: FIXES (src/lib/sparql/emit-narrow.f:663) fills a heads vector as long as all of PLAN-VARIABLES on every DROP-UNFIXED call (emit-narrow.f:821, from NARROW :1108), so a nest's narrowing cost grows with all variables of all levels (np3: 45 per n^2 in a sub-SELECT chain, 7.5 per k^2 in an EXISTS nest). Acceptance: a call's cost grows with the items and fixes it reads, not with the plan's variable count; SQL and peaks unchanged. Depends: none. Claim: unassigned.
