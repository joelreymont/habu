---
title: "Narrow a group's items before its nested groups"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:45:42.772672+01:00"
---

Problem: GROUP (src/lib/sparql/emit-fold.f) compiles its nested OPTIONAL, UNION and { } groups (ITEMS) before it NARROWs its own items, so each nested NARROW runs PRUNE and DROP-UNFILLED over the parent's items so far for the first time in its own context, its kills undone by RESTORE-ALIVE, and the parent runs them once more at the end; the repeats grow with the number of sibling nested groups. PRUNE plus DROP-UNFILLED are 10.9%, 10.1% and 14.8% of compile CPU on corpus queries zq-tender:1381, :1081 and qbig, the parent's items 26-47% of PRUNE's work. The repeat is needed while the parent narrows last: leaving the parent's items out changes the SQL (qmed 3,450 to 4,809 bytes). Acceptance: a trial that narrows the parent's items before its nested groups, measured: compile CPU before and after, every changed statement explained (pins taken on a narrower parent may kill more), corpus answers unchanged. Depends: none.
