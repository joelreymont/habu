---
title: Test the SPARQL rows reader and a pruned fold
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T16:22:23.311760+01:00"
closed-at: "2026-11-30T16:26:43.338251+01:00"
---

Problem: store-test.f has no case that rejects a malformed rows (store.f READ-ROWS), and no emit test folds two rows unions where one reads a source whose F the other lacks, the PRUNE case that keeps ROW-ORIGIN off -1. Acceptance: a store-test case rejects a malformed rows at its place; an emit test folds such unions into one union with no branch of the lone F. Depends: none. Claim: unassigned.
