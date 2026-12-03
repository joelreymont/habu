---
title: "Add JSON:COPY-MEMBERS"
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T21:00:30.562331+01:00"
---

Problem: a program writing an object that holds another object's members plus its own walks the members itself; Niwa keeps a private copy (niwa src/ops.f:140-146) and needs it for its save and restore tools (otto, Niwa, 2026-12-03). Acceptance: JSON:COPY-MEMBERS ( ^JSON:writer JSON:value -- ^JSON:writer ) writes each of an object value's members, WRITE-COMMA before each, in src/lib/json/copy.f, tested; installed. Depends: none. Claim: unassigned.
