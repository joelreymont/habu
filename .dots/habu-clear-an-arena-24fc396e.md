---
title: "Clear an arena's span heads in one fill"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T07:33:05.147124+01:00"
---

Problem: src/lib/arena.f RESTORE's EMPTY branch clears the span list heads one by one, 13 turns on master (PAST LOWEST) and 14 on the open-span lane (PAST OPEN), about 29 instructions a turn (a bl to HEAD each), about 406 per parse to zero 112 contiguous bytes; one SPAN:FILL over spans does it in about 45, since no head is 0 (src/lib/adt/nullable.f:13). Measured by arenafast2 and arena3 (/home/joel/carl-briefs/zen-load/arenafast2-out.md section 8, arena3-report.txt). Acceptance: RESTORE's EMPTY clear is one fill; every profile case's parse-instr falls by the loop's cost; arena-test.f rc 0; no peak up. Depends: the open-span arena change (kmzzlqmx) landed. Claim: unassigned.
