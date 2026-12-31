---
title: "Give a write's freed memory back with it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-27T11:46:22.834068+01:00"
---

Problem: a task that used a store once and then waits keeps pages of what the store's session freed. .out/carl/t/carl-trim's hold.f (no Zen) parks a task after one use: none 33,472 bytes, read 90,816, write 127,680, four writes 152,256, publish 74,432. The first FS:ANSWER (src/lib/fs.f) takes a path buffer of 4,096 bytes that the task keeps, just above the session's freed block of 29,008, so no trim, at any threshold or before the wait, reaches that block. About 20 KB after a read, 24 KB after a write and 49 KB after four stand outside the malloc arena, not yet traced. A mapping of its own for the session's block doubles a read session's time, so that is not a way. What the store root's publication keeps is habu-resolve-a-store-ed0b2858. Acceptance: a task parked after a write holds within one page of what it held before, with a write's speed as before. Depends: none. Claim: unassigned.
