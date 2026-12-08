---
title: "Count a nested OPTIONAL's planning cost"
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T03:57:41.756603+01:00"
---

Problem: n OPTIONALs written by branch (src/lib/sparql/emit-arms.f BY-BRANCH) nest each level's CTE inside the next and carry k columns at depth k; PostgreSQL plans them in about 78*n^2 KB while the join search window counts 572 KB per level: at n=28, 60,933 KB planned against 16,160 counted. Acceptance: for any n the variable limit allows, PostgreSQL's planning memory of such a statement stays within twice its counted sum, or the form plans in memory linear in n; answers unchanged. Depends: none.
