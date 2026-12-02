---
title: Let a part shape list its constants
status: closed
priority: 2
issue-type: task
created-at: "2026-12-02T17:38:22.708057+01:00"
closed-at: "2026-12-02T18:58:46.404329+01:00"
---

Problem: Zen's state and operator columns hold a few fixed words; Zen sets constraint_exclusion (1.3-1.5 ms planning per query) to skip sources that cannot hold a queried word, and keying the words reads unscoped rows across scopes. Acceptance: a part shape's `values` lists the constants it holds; a branch whose constant is unlisted is dropped at compile time, tested in store-test.f and emit-test.f. Depends: none.
