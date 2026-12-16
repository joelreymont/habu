---
title: "Name an atomic write's sibling after its destination"
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T12:22:22.731832+01:00"
---

Problem (kevin, Tender review): FS:ATOMIC-WRITE-FILE and FS:RESERVE-SIBLING write through a sibling named .tmp-<seed>-<attempt> (src/lib/fs-mutate.f BUILD-SIBLING, SIBLING-LEN-MAX), which names no destination, so a process SIGKILLed inside a write (Tender's children are SIGKILLed when they overrun) leaves a file that, in a directory several writers share, no owner can attribute or safely remove without breaking another live write. Consumers read the current form: Zen's docs/server.md cleans with rm -f "$originals"/.tmp-*, Zen's src/original-store.f and Maki's src/build.f describe it. Acceptance: a design (with an adversarial review) for a sibling name an owner holding its destination's lock can recognise as its own (e.g. keeping the hidden dot prefix: .<name>.tmp-<seed>-<attempt>), settling names near the OS name limit and SIBLING-LEN-MAX's room rule (whether a directory has room must not depend on the seed), with Zen's and Maki's owners told before an install; then the change with a test. Depends: none.
