---
title: Delete the never-read variable origin plane TVI
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T21:35:18.639379+01:00"
---

Problem: src/core/checker.f TVI (TVI-P, TVI@, TVI!) is written at variable copy, clear and fresh-variable sites but nothing in src, tools or test reads it. Acceptance: TVI and its writes are gone; every verdict and message unchanged on the 9351 checker programs. Depends: none.
