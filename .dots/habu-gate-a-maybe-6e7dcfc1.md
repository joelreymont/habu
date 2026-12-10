---
title: "Gate a maybe value met in an OPTIONAL's ON"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T10:34:10.248810+01:00"
---

Problem: an OPTIONAL whose table is a union (the SIDE-TABLE path in src/lib/sparql/emit-fold.f, +OPTIONAL-TABLE) meets a maybe value in its LEFT JOIN's ON, written as (u.s IS NULL OR v = u.s), which PostgreSQL keeps as a Join Filter: each outer row reads the whole union. emit-binding.f's header leaves 'a meeting in an ON' as it is. Form OV (/home/joel/carl-briefs/zen-load/forms/OV-*.rq) reads 9.22M rows at nesting 6 and 28.30M at 8 in these rescans alone, the same with or without dot habu-gate-a-maybe-877bb391's fix (ovgate-report.txt in that directory). Acceptance: an OPTIONAL's union side reads by index where the maybe value is bound; OV's rows read grow linearly with nesting once both dots are met. Depends: none. Claim: unassigned.
