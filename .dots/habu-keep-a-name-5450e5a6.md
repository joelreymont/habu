---
title: Keep a name valid while SYM-INTERN grows the pool
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T23:47:09.675245+01:00"
---

Problem: src/core/checker.f SYM-INTERN stores the package before the name; when the package is new and the name is a span inside the symbol pool, growing the pool may leave the name pointing at moved memory (read by the sym-fold lane, not reproduced). Acceptance: a test interning a pool-span name under a new package across a pool growth fails before and passes after the fix, or the hunt shows no caller can pass a pool span and SYM-INTERN's comment says so. Depends: none. Claim: agent=worker workspace=.jj-ws.noindex/sym-pool.
