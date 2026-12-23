---
title: Read /proc/meminfo whatever its size
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:57.152870+01:00"
---

Problem: src/lib/os-memory.f reads /proc/meminfo into a 16 KiB buffer (MEMINFO-CAP, "the file is under 2 KiB") and throws when it is larger: a fixed cap Habu set itself on what the OS gives (Joel: remove caps we do not need). Acceptance: AVAILABLE and LIMIT read the whole file whatever its size; MEMINFO-CAP is gone; os-memory's suite passes. Depends: none. Claim: unassigned.
