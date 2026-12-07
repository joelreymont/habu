---
title: Compile typed EXISTS filters within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:22:52.932914+01:00"
---

Problem: with a type stated on the string and number shapes of test/sparql/wide-store.json, emit-test's family exists-optional-filters maps 1,114,112 bytes at size 70, over the settled 1 MiB for a query of at most 16,384 characters. Acceptance: the cause measured and removed, the family checked on a store whose shapes state types, statements unchanged. Depends: none.
