---
title: Run no collector pass for an empty write
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T16:17:28.034904+01:00"
---

Problem: DATABASE-GC-NEXT holds CONFIGURE's 1024 until ESTIMATE-OPEN stores it (src/lib/db.f), so a write that grows nothing (Zen's start commits one with the end unchanged at 385,186) signals the collector due; landing during a pass, it makes a second pass whose ESTIMATE walks the just-published pair (COPY-COST read 147,382 pages) for nothing. Evidence: /tmp/carl-reread/logs r1-r9 (retry=0 due=1) against neubau-logs n1-n6. Acceptance: a write signals the collector only when the store has grown past the threshold the last estimate set, and no pass follows a cutover unless a write grew the store. Depends: none. Claim: unassigned.
