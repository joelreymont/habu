---
title: "Answer OS-MEMORY:AVAILABLE and LIMIT on macOS"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T04:38:55.458656+01:00"
---

Problem: src/lib/os-memory.f's AVAILABLE throws E-AVAILABLE on macOS (no /proc/meminfo), and LIMIT (lane memlim) will throw E-LIMIT there, so a Zen built on macOS cannot start once its dispatcher reads the room for document attempts (Zen design .out/lanes/dbound-design.md §3 item 5, §12). Acceptance: on macOS, AVAILABLE answers the memory the process can still be given without swapping (from host_statistics64's free, inactive and purgeable pages, or the documented equivalent) and LIMIT answers hw.memsize; os-memory-test.f passes on a Mac; the header comment states the macOS sources. Depends: none. Claim: unassigned.
