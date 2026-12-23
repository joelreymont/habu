---
title: The Windows rows test runs in a suite
status: open
priority: 2
issue-type: task
created-at: "2026-12-23T20:18:13.316699+01:00"
---

Problem: src/os/windows-x86-64/rows-test.f sits in src and runs in no suite (its header says so); arm64 has no test in a seam directory. Source: Joel 2026-12-23 "why is x86 different from arm? should it not be the same?"; census of master 13f6ac5d. Acceptance: the test lives under test/ and runs in a suite on a host that runs it. Depends: habu-run-the-windows-e9629b5f. Claim: unassigned.
