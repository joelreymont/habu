---
title: Drop fmt.f requires nothing calls
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T12:04:42.639853+01:00"
---

Problem: src/lib/net/http-response.f :16, src/lib/net/bearer.f :78 and src/lib/date-zone.f :27 require src/lib/fmt.f but call no FMT word since REASON:FOUND-BYTE. Acceptance: the three requires are gone and every file that loaded fmt.f only through them requires it itself; check.f passes on each and its callers. Depends: none. Claim: unassigned.
