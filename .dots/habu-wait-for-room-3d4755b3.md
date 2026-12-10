---
title: Wait for room when a full server refuses an empty pool
status: active
priority: 2
issue-type: task
created-at: "2026-12-10T20:55:09.467747+01:00"
---

Problem: src/lib/pg-pool.f's BORROW-MACHINE treats PostgreSQL's 53300 (too many clients) as the pool's limit and waits for a release of its own, but a pool that holds no connection fails the borrow at once; Tender's and Zen's suites then die whenever the shared test server is full (approving-test and bidding-test on 2026-12-10, 93 refusals in a minute on spark, fixture-fail lane). Acceptance: a borrow refused with 53300 while its pool holds none waits with backoff and tries again until the borrow's deadline, then fails as today; spec/PgPool.tla's Full models it and TLC passes on norbert's yes; a pool test shows a borrow that is refused, then admitted when room frees. Depends: jerry's puvtkupq (Close a pooled connection idle past its bound). Claim: agent=worker workspace=.jj-ws.noindex/pool-full.
