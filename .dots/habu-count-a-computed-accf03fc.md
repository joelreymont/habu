---
title: Count a computed REPLACE replacement without a query per row
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T09:14:52.901050+01:00"
---

Problem: for a replacement computed per row (such as STR(?l)), replace_operand (src/lib/sparql/runtime.sql:1617) runs per row and counts its group references with a GROUP BY (:1650) per row. Acceptance: a computed replacement's references are counted inside its translation loop, no query per row; answers and rejections unchanged; rows per ms before and after. Depends: none.
