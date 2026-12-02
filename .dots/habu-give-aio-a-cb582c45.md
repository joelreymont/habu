---
title: Give AIO a macOS host layer
status: open
priority: 2
issue-type: task
created-at: "2026-12-02T13:08:01.928996+01:00"
---

Problem: src/lib/aio.f:69 requires a host layer only for Linux (src/lib/aio/linux.f), so AIO has none on macOS. Acceptance: the AIO tests (src/lib/aio-test.f) pass on macos-aarch64. Depends: none. Claim: unassigned.
