---
title: An inferred type prints as its declaration spells it
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T21:39:55.521826+01:00"
---

Problem: a diagnostic's `= inferred:` line prints a qualified named type folded to lower case beside the declared one: `= declared: ^ARENA:arena --` / `= inferred: ^arena:arena --` (the E-LOCAL-ESCAPE at emit-test.f:1869 in the reproducer of dot habu-a-rejected-require-9d4bfe7a), so a reader sees two types where there is one. Acceptance: an inferred named type prints with its declaration's spelling, covered by a test in test/load-reject-diag-test.f. Depends: none.
