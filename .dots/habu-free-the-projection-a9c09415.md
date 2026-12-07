---
title: "Free the projection's unread records before the write"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T00:20:46.982537+01:00"
---

Problem: SELECT-SQL's projection (src/lib/sparql/emit.f: SELECT-SQL, +PROJECTED, +OBJECT) leaves 112,188 bytes the statement's write never reaches on the 120-group long-FILTER reproducer (emit-test.f HEAVY-OPT-NESTED-SUM): 851 NEW-SQL rels of 64 bytes, 120 records of 328 and a 12,792-byte NEW-BINDINGS vector, all in the plan's allocator, which keeps them to the statement's end; the peak is reached in that phase. Acceptance: the projection keeps only what the statement reads, and that reproducer's projection phase adds no record the write does not reach, with every emit-test compile's SQL unchanged. Depends: none. Claim: unassigned.
