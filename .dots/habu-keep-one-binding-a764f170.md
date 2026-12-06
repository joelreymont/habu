---
title: Keep one binding list per projection
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:19:11.727520+01:00"
---

Problem: a SELECT with k aliases holds three k-binding vectors (104 bytes a binding): the EXTEND relation's (src/lib/sparql/emit.f EXTEND, grown one push at a time from empty by BIND, emit-binding.f), the projected columns (+PROJECTED, emit.f, sized exactly) and the derived table's columns (ALIASED-IN, emit-table.f, a copy of the projected ones relabelled through SET-COLUMN). At emit-test's counts family k=480 that is 153,296 bytes, 27,040 more in the EXTEND vector's old copies, at a 917,504 peak. Acceptance: the projection's derived table relabels the projected columns in place, the EXTEND relation's bindings never grow while EXTEND runs, and the counts family's peak at k=480 drops by at least the bytes they held. Depends: none. Claim: unassigned.
