---
title: Make patchelf accept a program hb links
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T08:24:00.208272+01:00"
---

Problem: patchelf aborts on Habu's Linux programs (carl), which suggests an ELF layout the standard tools do not expect. Cause unknown. Acceptance: the cause found; patchelf --print-rpath and readelf -d run clean on a program hb links, by a test, or the cause shown to be patchelf's own. Depends: none. Claim: unassigned.
