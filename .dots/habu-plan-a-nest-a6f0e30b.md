---
title: Plan a nest of EXISTS kept as SubPlans in bounded time
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T04:42:51.442287+01:00"
---

Problem: an EXISTS that PostgreSQL keeps as a SubPlan (convert_EXISTS_sublink_to_join and simplify_EXISTS_query, subselect.c, give up on it) and whose group reads a UNION ALL has its qual copied into both arms; nested K deep, planning walks 2^K plan states, and at K=69 a plain EXPLAIN ran past 7 minutes on PostgreSQL 18 and ignored pg_cancel_backend and pg_terminate_backend (/home/joel/carl-briefs/zen-load/nest69/). A nest whose every level is one source union under a whole WHERE conjunct is joined and plans in 0.6 s at K=69; these levels are still SubPlans: an EXISTS under OR or in a projected or FILTER expression, a level with a WITH, a WHERE that reads no enclosing row or calls a volatile function, a level of two source unions, and an OPTIONAL union read by branch. Acceptance: the PostgreSQL 18 code that runs without an interrupt check, cited; every nest depth of these forms the compiler accepts plans within 64 MB and is cancellable, or is rejected; answers equal master's where master answers; no Zen corpus statement slower. Depends: none.
