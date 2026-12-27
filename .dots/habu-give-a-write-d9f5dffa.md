---
title: "Give a write's freed memory back with it"
status: active
priority: 2
issue-type: task
created-at: "2026-12-27T11:46:22.834068+01:00"
---

Problem: a task that used a store once and then waits keeps the pages of what the store's session freed: its malloc arena stays larger by about the session's block and what the write took. /tmp/carl-wave/callbench/wait/hold.f (hold.sh; no Zen) parks a task after one use, on master: none 37,248 bytes, read 90,496, write 151,936, four writes 151,936; publish 74,112, log 57,856, json 45,440, arena 57,728. The session's block is 28,872 bytes of handle, its record and three path rooms sized by the root path; a write's also takes a block of 33,840 under DB:STAGE, and a spare arena chunk and the JSON cursor's scratch add about 15 KB. A mapping of its own for the session's block doubles a read session's time, about 7 to 14 us of CPU (/tmp/carl-wave/report-ownmap.md), so that is not a way. A trial with blocks of 16 KB and more mapped on their own, and one trimming the arena before the wait, took 23 to 57 KB off a Zen call at its second wait. What the store root's publication keeps (20 KB of path buffers and stack) is habu-resolve-a-store-ed0b2858. Acceptance: a task parked after a write holds within one page of what it held before, with a write's speed as before (measured: a map and an unmap for each handle must not cost more than they give). Depends: none. Claim: agent=carl workspace=.jj-ws.noindex/carl-ownmap.
