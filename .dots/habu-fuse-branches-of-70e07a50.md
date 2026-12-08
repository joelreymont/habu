---
title: Fuse branches of one table under different tests
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T00:48:11.065105+01:00"
---

Problem: union branches whose sources read one `rows` FROM item under different `where` tests are never fused (src/lib/sparql/emit-union.f PROBE-BRANCH, emit-arms.f LEADER compare RELATION-TABLE), so a Zen `?s ?p ?o` reads sparql_said_rows five times and the fact and node rows twice each. Fusing them cuts planning memory 31-43% in seven shapes, but raises it 49% where a test several branches share is then written once per VALUES row. Acceptance: such branches fuse, a test that several but not all of them share is written once, the same rows are answered, and no Zen corpus query runs slower or plans in more memory. Depends: none.
