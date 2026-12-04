---
title: Find a task exit row without walking chunks
status: open
priority: 2
issue-type: task
blocks:
  - habu-close-only-the-b8ed2ba8
created-at: "2026-12-04T19:15:44.997309+01:00"
---

Problem: src/lib/task.f EXIT-ROW-AT walks the chunk list from the newest chunk to the one holding the row, one link per EXIT-CHUNK-ROWS (about 680) run rows, on every TASK-EXIT-LINK-AT and EXIT-OWED-AT past the table; GENIO's row lookup had the same walk and cost 293 ms against 2 ms per 100,000 writes at 40,000 rows. Acceptance: a run row's lookup costs the same with 1 and with 100,000 run rows handed out, measured; one doubling-directory mechanism serves both this and src/lib/genio-core.f ROW-PLACE, not a copy. Depends: Close only the GENIO open a handle names. Claim: unassigned.
