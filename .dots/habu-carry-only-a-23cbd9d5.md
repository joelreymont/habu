---
title: "Carry only a predicate's term kinds"
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T06:14:26.018961+01:00"
---

Problem: each output variable of a knowledge.quad scan carries 8 typed columns (the COALESCE of 8 term calls), about 120 KB of planning memory per scan, 39 KB of it from inlining the term functions (hunt pscan, spark /tmp/carl-pscan). A predicate whose store declares its object kinds needs only those columns. Acceptance: a scan of a predicate with declared kinds writes only their columns; star-169 plan memory falls by that share; answers equal; no accepted size down. Depends: none.
