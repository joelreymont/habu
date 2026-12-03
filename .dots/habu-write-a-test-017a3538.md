---
title: Write a test failure record of any length
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T10:03:13.197696+01:00"
---

Problem: src/lib/test/record.f:11 caps a TFAIL record at 512 bytes (TREC-CAP) and TREC-C+ (:20-23) throws E-STR-CAPACITY past it, so a failing case with a long label (a SPARQL query) ends the whole run instead of being recorded; sparql-test.f exited 85 this way. Acceptance: a failing case with a 600-byte label prints its whole record and the run goes on; no fixed buffer holds a record. Depends: none. Claim: unassigned.
