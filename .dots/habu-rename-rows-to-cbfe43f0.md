---
title: Rename ROWS to POOL
status: open
priority: 2
issue-type: task
created-at: "2026-12-06T21:28:40.196676+01:00"
---

Problem: the shared library of records that tasks borrow and give back by handle (src/lib/rows.f, package ROWS, callers src/lib/genio-core.f, src/lib/task.f, src/lib/aio.f; specs spec/Rows.tla, spec/GenioRows.tla) is named for table rows, jargon nothing else in Habu uses; Joel chose POOL (2026-12-06). Acceptance: the package is POOL in src/lib/pool.f with src/lib/pool-test.f and a pool suite; its words, its type and its comments, and the private names its callers built on it, say pool and entry, never row or table; the specs and spec/README.md follow; rg -i finds no ROWS package word or row-vocabulary name left in src/, test/, spec/ or docs/; every suite that ran it passes. Depends: none. Claim: unassigned.
