---
title: "State SQLITE's failure on its throw, not in a log line"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T14:51:58.064836+01:00"
---

Problem: src/lib/sqlite.f REPORT (:100-109, also MISUSE) writes every SQLite failure to fd 2 through LOG:ERROR, against log.f:3-5 (a failure its callers catch to go on is stated on the throw with REASON:STOP and not logged), and throws a bare E-SQL, E-CORRUPT or E-FULL, so REASON:TEXT$ of the caught code is empty (kiba via jorge, reproducer spark:/tmp/jorge-sqlite-reason/README.md). Acceptance: each failure is stated on its throw through REASON (SQLite's message and extended code), no line on fd 2, with a test. Depends: none. Claim: jerry, lane jb-sqlreason.
