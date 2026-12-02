---
title: "Reject a library-less FUNCTION: section in check.f"
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:24:04.569769+01:00"
---

Problem: tools/check.f --verify-only accepted a public FUNCTION: section with no LIBRARY/PROCESS-SYMBOLS before it, which the engine build rejects E-FFI-LIBRARY (hit by the OS-PROCESS and OS-TASK moves). Acceptance: check.f --verify-only rejects such a section with the build's diagnostic. Depends: none. Claim: unassigned.
