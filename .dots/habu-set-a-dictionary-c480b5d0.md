---
title: Set a dictionary flag without a code patch
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T14:12:19.536305+01:00"
---

Problem: XREF:FLAG-SET (src/habu/xref.f near :378) sets a record's flag through patch32, which syncs a whole cache line as for code (BPATCH32 src/habu/habu1.f near :2848); patch32 is 1.1% self of the Zen load (Zen load profile on master d1220161, /tmp/jb-zenprof). Acceptance: a flag write that is data, not code, stores without the code sync (or the reason from the code that the record lies in code the CPU may execute), with stage 3 = stage 4, the suite, and the Zen load's instructions lower and cycles no higher. Depends: none.
