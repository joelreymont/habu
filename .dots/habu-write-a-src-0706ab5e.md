---
title: "Write a source's substituted variable only where read"
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T23:35:14.461706+01:00"
---

Problem: a source a union branch reads writes the substituted variable as a column (SELECT u.s AS v1 ... WHERE u.s = t1.v1) though nothing reads it there. Acceptance: such a source writes only the columns something reads; no join condition changes. Depends: none. Claim: unassigned.
