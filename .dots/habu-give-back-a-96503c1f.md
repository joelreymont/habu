---
title: "Give back a heap's own records"
status: open
priority: 2
issue-type: task
created-at: "2027-01-01T12:42:03.587371+01:00"
---

Problem: BLOCK-HEAP (src/core/block-heap.f) never unmaps the mappings that hold its heap records; they are used again, so a process keeps those of the most tasks it ever ran at once. Acceptance: measured for 10,000 tasks at once then none; where it is more than a page or two per thousand, the records go back once no task uses them, else this dot says the figure and closes. Depends: none. Claim: unassigned.
