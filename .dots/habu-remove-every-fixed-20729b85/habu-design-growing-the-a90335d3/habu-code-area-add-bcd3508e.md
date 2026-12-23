---
title: "Code area: add CODE:START and CODE:END"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-23T10:32:51.737855+01:00"
closed-at: "2026-12-23T10:44:29.452065+01:00"
---

Problem: the code area's bounds are compile-time constants (layout.f REGION, CODE-CEILING, DICT-SIZE) baked into every reader, so the region cannot be sized from the image (design /tmp/jerry-bugs/design-engine-caps-out.md item B). Acceptance: two header cells every boot stores (arm64 Linux and macOS, x86-64 Linux, Windows, stripped programs), read by CODE:START (the first address code may occupy) and CODE:END (the first it may not reach), values equal to today's; a test. Names: Joel 2026-12-23. Census /tmp/jerry-bugs/census-code-area-out.md lane L2. Depends: none. Claim: unassigned.
