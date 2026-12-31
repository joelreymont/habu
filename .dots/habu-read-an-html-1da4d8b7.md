---
title: Read a legacy page without holding its text
status: open
priority: 2
issue-type: task
created-at: "2026-12-31T13:58:37.109902+01:00"
---

Problem: HTML-STREAM (src/lib/html-stream.f) reads a page as events with no tree, but needs its text whole: a UTF-8 page may be a mapped file, while SOURCE decodes a page in any other encoding into memory whole (a 33.5 MB buffer, 50.3 MB at the peak, for a 23.5 MB page). Acceptance: such a page is read with memory that does not follow its size, its events those it gives today. Depends: none. Claim: unassigned.
