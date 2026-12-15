---
title: "Name the kernel object's layout once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T19:18:51.109136+01:00"
---

Problem: src/habu/kernel-format.f states the kernel object's layout only as prose in its header; its writer (package KERNEL-OBJECT: U64+, SECTION, SYM+) lays it in code, link-kernel.f's reader hard-codes it (the header's size as a bare `40 AT !` near :216, the sections walked in code), and test/kernel-homes.f (c74394ae) keeps a third small parser of it, so a layout change must be made in three places and a missed one misreads silently (found by the catch-registers lane). Acceptance: the header size, each section's order and cells per entry named once in kernel-format.f (or one reader the others use), and the writer, link-kernel.f's reader and the kernel-homes test all use those names; stage 3 = stage 4; the suite passes. Depends: none.
