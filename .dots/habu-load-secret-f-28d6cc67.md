---
title: Load secret.f on macOS
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T21:02:00.687811+01:00"
---

Problem: src/lib/secret/macos.f:7 requires linux.f, whose HB-TARGET-LINUX? ?TARGET (linux.f:8) stops every macOS build that loads secret.f (E-TARGET, rc 70); src/lib/secret-test.f:7 requires linux.f on every target. Acceptance: a macos-aarch64 cross-build of a program requiring secret.f builds, and the secret suites load on macOS. Depends: none. Claim: unassigned.
