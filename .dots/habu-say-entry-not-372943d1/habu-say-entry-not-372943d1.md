---
title: "Say entry, not row, for a table's entries"
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T23:39:00.913966+01:00"
---

Problem: Joel called "rows" jargon ("what the fuck are rows? ... what is this in human english?") when the ROWS package was renamed POOL, but comments and names across src/lib still say row for an entry of an in-memory table or pool, e.g. src/lib/task.f:27-60 (AT-EXIT rows, callback rows), src/lib/net/bearer.f:38 (ROWS-LOCK), src/lib/aio/windows.f:20-22 (ROW-TAKE), src/lib/ffi-abi.f:4-12, src/lib/net/mcp.f:59-65, src/lib/json/equal.f:12-15. Acceptance: no comment or name in src/ or tools/ says row or rows except for a database, query-result, CSV or text-grid row; renamed words keep every caller building; the suites of the touched files pass. Depends: none. Claim: unassigned.
