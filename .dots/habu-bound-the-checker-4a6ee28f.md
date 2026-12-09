---
title: Bound the checker on two quotations of different facts
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T01:16:45.853969+01:00"
---

Problem: `: T1 ( [ -- ] -- ) drop ; : T2 ( [ -- renders ] -- ) drop ; : SAME ( a a -- ) 2drop ; : R ( -- ) [: T1 ;] [: T2 ;] SAME ;` makes hb --load grow without end (killed at 21 GB; about 1 GB in 16 s under a 3 GB cap); the literals swapped do the same; the same pair through `one<a>` loads in under a second (/tmp/jerry-unm/q/g1.f to g4.f). Acceptance: R gets the load's answer in time and memory like the one<a> form. Depends: none. Claim: unassigned.
