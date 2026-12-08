---
title: "Count a result frame's copies"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T15:01:08.535481+01:00"
---

Problem: own-optionals at 113 plans in 80,904 KB: the result frame copies the core's JOIN column lists (69,284 KB framed, 19,577 alone). Acceptance: its largest accepted size plans within 64 MB, measured with KB-ON, the frame's copies counted. Depends: habu-run-sibling-exists-9bf1a7ac, habu-keep-a-store-917cd7ef.
