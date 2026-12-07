---
title: "Read a part's last object once per build"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:49:32.145722+01:00"
---

Problem: src/habu/linker.f PART-FRESH? reads a part's object through READ-OBJECT (:3776) and, when the part compiles, COMPILED-TIME reads the same path again through PRIOR-READ (:3785): a cold engine build opens each of its ~435 missing objects twice (strace in the mkdir hunt), and a stale object is read whole twice. Acceptance: each part's object is opened at most once per build; a cold engine build's .hfo ENOENT opens equal its object count. Depends: none. Claim: unassigned.
