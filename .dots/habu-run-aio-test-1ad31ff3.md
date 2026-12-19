---
title: Run aio-test where epoll does not exist
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T14:42:13.496135+01:00"
---

Problem: src/lib/aio-test.f calls TEST-WAIT:WAIT-BLOCKED and TEST-WAIT:FOR-WAIT-BLOCKED with no target guard, and src/lib/test/wait.f defines them only on Linux and Windows, so the aio suite (test/gate-stdlib-cases.f, run on every target) fails to load on macOS. Acceptance: SUITE aio passes on macOS arm64 with the same cases as on Linux. Depends: a macOS host to run it. Claim: unassigned.
