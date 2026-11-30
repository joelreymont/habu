---
title: Publish one tree when two installs race
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T14:39:42.249787+01:00"
---

Problem: test/install-e2e.f BOTH (two installs at once) failed once in a full suite run on spark: one install exited 85 with error[E-FS-STAT] (-2101) thrown from tools/install.f:173 MAIN; the same test passes alone. tools/install.f MAIN runs PATHS! and CHECK before it takes the trees lock (:165-168), so something an install reads outside the lock can change under it. Acceptance: the named cause, then two installs at once always publish one tree whole; install-e2e passes under a full suite's load. Depends: none. Claim: unassigned.
