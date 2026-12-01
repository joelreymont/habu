---
title: Build each SPARQL union branch once
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T10:39:25.734853+01:00"
---

Problem: an unkept union builds each branch twice, once for the union's columns (UNION-START) and again to write it (UNION-SQL), and the node CTE does the same (NODE-COLUMNS, NODE-UNION): node queries on 2-32 source stores compile 3-8% slower than when their branches were kept (NODES' profile samples doubled). Acceptance: no union branch is built twice to be written; statements unchanged; every compile within 1 MiB; cpu-us of /tmp/nbrev/probe/small.f and graphs2.f at or below their pre-region figures. Depends: none.
