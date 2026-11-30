---
title: "Find a folded union's run per branch without scans"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T17:16:51.367636+01:00"
closed-at: "2026-11-30T17:44:36.268812+01:00"
---

Problem: src/lib/sparql/emit.f +JOINED runs ROW-ORIGIN and then LIVE-OF, each a scan of a folded union's choices, for every branch of the fold: about 960,000 choice visits for 5 patterns over 400 description sources. Acceptance: each branch finds each folded union's records of its F without scanning that union's choices; every statement unchanged. Depends: none. Claim: unassigned.
