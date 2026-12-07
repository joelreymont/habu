---
title: "Free an arena's lone block in constant time"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:22:53.585446+01:00"
---

Problem: LONE-OF and UNLINK-LONE (src/lib/arena.f) walk the list of blocks mapped alone at each resize or free of one, so an arena holding many large blocks pays for all of them each time; read from the code, not measured. Acceptance: the cost measured over a growing count of such blocks, then constant per resize and free, or the dot dropped with the numbers if no arena holds enough for it to show. Depends: none.
