---
title: Delete the test-only x86-64 syscall stencils
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T10:16:58.906830+01:00"
---

Problem: SYS-EMIT-WRITE, SYS-EMIT-EXIT and SYS-EMIT-SVC (src/os/linux-x86-64/sys.f:181-183) are reached only by test/x86-64-emit.f, and that file's header says it imports its assembler unrequired though it requires both. Acceptance: the words and what only they read are gone, the header is true, test/x86-64-emit.f passes. Depends: none.
