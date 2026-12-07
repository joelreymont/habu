---
title: "Bound a path's alternatives before they recurse"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:47.231014+01:00"
---

Problem: CHAIN-MEMBERS (src/lib/sparql/emit-item.f:1486) recurses over a path's whole `|` chain before PATH-UNION's CHECK-READS rejects a long one, so its depth is bounded only by the 16,384 characters a query may have, about 8,000 alternatives; no test reaches it. Acceptance: a query of 16,384 characters of `|` alternatives compiles or is rejected with its message, within the return stack and 1 MiB; held by a test. Depends: none.
