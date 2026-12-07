---
title: Read a union of one live branch as its group
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T17:40:52.185518+01:00"
---

Problem: where narrowing leaves a UNION one live branch, the statement still reads it as a union: a derived table that projects every value, read or not, with its label joins, so the group around it can neither share the branch's rows nor narrow by them (seen on src/lib/sparql/emit-branch*.f output; the corpus not counted). Acceptance: such a branch's items join the group as if written there, or the dot is dropped with the corpus's count and the measured cost; answers unchanged. Depends: none.
