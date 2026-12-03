---
title: Answer DISTINCT as fast as GROUP BY
status: open
priority: 2
issue-type: task
created-at: "2026-12-03T12:57:09.346047+01:00"
---

Problem: SELECT DISTINCT ?p WHERE { ?s ?p ?o } takes 1,987 ms on base sap of a copy of live zen where the same rows by GROUP BY ?p take 106 ms. Acceptance: DISTINCT within the spread of the GROUP BY form's time, rows unchanged. Depends: none.
