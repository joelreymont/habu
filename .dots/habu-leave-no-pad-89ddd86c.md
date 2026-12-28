---
title: "Leave no pad in a thread's freed arena"
status: open
priority: 3
issue-type: task
created-at: "2026-12-28T15:21:22.902520+01:00"
---

Problem: src/os/linux/elf.f:195 HEAP-TRIM-BYTES sets malloc's trim threshold at start (src/arch/arm64/boot.f:103, src/os/linux-x86-64/boot.f:129), yet glibc's top pad stays 128 KiB, so a trim leaves that much in each thread's arena: a server that once ran 126 threads holds 17.7 MB by nothing (Zen's reading-at-limit: a peak of 72.3 MB, 61.9 with the pad at 0; processor time the same). The measurements and a reproducer: /tmp/carl-jerry-toppad.md. Acceptance: the start-up sets M_TOP_PAD (-2) to 0 beside the threshold on both targets; after many threads have ended, their arenas hold no pad, by a test that counts; docs/architecture.md stays true. Depends: none. Claim: unassigned.
