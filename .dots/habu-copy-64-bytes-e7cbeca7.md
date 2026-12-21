---
title: Copy 64 bytes a step in arm64 copy-forward
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T11:07:49.263711+01:00"
---

Problem: src/habu/habu1.f:3877-3888 BCOPYFORWARD moves one cell per 8-instruction step, where BFILLBYTES moves 64 bytes a step (:3898) and x86-64 uses rep movsb (src/habu/kernel-x64.f:3395); it is 8.67% self of a Zen meaning search at s8000 (carl, /tmp/carl-searchdz/design.md section 10) and under every db.f body read. Acceptance: copy-forward on arm64 moves 64 bytes a step where the overlap allows it, copies every overlap and count right (test/prim-cases.f), and retires fewer instructions on a large copy, measured. Depends: none. Claim: jerry, lane jb-copyfwd.
