---
title: "Check the store's maps on Windows"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T01:13:54.586256+01:00"
---

Problem: the shared map's Windows behaviour is reasoned, not run. (1) EXTENT-PAGES (src/lib/db.f) caps a Windows extent at the committed pages the file held, on the ground that a view past the file's end, or a section of size 0, bars a truncate: unrun. (2) db-test.f's MAP-CASES and OWN-PAST have run only on Linux and macOS. (3) The database keeps the collector's checked copy mapped until GC-ON's finally (KEEP-SHADOW, SETTLE-SHADOW), so a discarded copy's files are unlinked while mapped: whether Windows lets the delete through. (4) lean-habu's BodyPage cold path does not model BODY! throwing on Windows when KIND!'s EXTENT-PAGES fstat fails (src/lib/db.f KIND!, BODY-PAGE). Acceptance: (1)-(3) shown on a Windows host (the db tests and a compaction that discards a copy pass there), each wrong one fixed at its cause; (4) BodyPage states that throw or the code no longer has it. Depends: none. Claim: unassigned.
