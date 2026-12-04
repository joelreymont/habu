---
title: "Speed up a warm build's linker"
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T02:34:22.636351+01:00"
---

Problem: a warm build of a trivial program costs 0.25-0.5 s CPU, its profile led by LINKER:SLOT-OTHER? (13.7%), code publishing (10%) and sha256 (7%); the file-objects suite runs ~180 such builds (~47 s CPU of its ~115 s). Acceptance: LINKER:SLOT-OTHER? no longer leads a warm trivial build's profile, and a warm build of test/fixtures/file-objects/bare-main.f takes less CPU than before (both numbers in the commit message). Depends: none. Claim: unassigned.
