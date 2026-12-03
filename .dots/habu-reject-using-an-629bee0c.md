---
title: Reject using an unknown package in check.f
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T19:37:11.088220+01:00"
---

Problem: tools/check.f --verify-only answers rc 0 for a top-level 'using NOSUCHPKGZZ', while loading rejects it with E-USING-UNKNOWN (src/habu/interpreter.f USING-UNKNOWN). src/core/checker.f OPEN-USING gives a name with no row NS-ENSURE's placeholder and leaves the rejection to the run, which --verify-only never makes. Acceptance: --verify-only rejects it with the loader's E-USING-UNKNOWN record and rc 70; a using of a package a deferred stretch may define stays accepted; a load makes the rejection once. Depends: none. Claim: unassigned.
