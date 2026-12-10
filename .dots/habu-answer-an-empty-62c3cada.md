---
title: Answer an empty arena request with a block
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T11:27:42.760100+01:00"
---

Problem: since 8f952041 ARENA:ALLOC (src/lib/arena.f) of 0 bytes answers a null address while the arena has no open span, where it answered the top before; Zen's src/document/structure.f reads that as a cell with no formula, so an Excel data table's empty formula is lost (review of 4ba3dfeb..2bd36377). Acceptance: an empty request answers an address that is not null, shown by a case in src/lib/arena-test.f. Depends: none. Claim: agent=stuart workspace=.jj-ws.noindex/arena-empty.
