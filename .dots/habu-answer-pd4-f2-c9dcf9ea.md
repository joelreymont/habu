---
title: Answer pd4-F2 and pd4-F2p on the grown corpus fixture
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T15:37:21.384372+01:00"
---

Problem: test/sparql/corpus/pd4-F2.rq and pd4-F2p.rq (BIND(EXISTS { a sub-SELECT, then ?m <urn:b>* ?z or + ?z, FILTER(?z = ?o) } AS ?t)) time out at the corpus measure's 20 s statement_timeout on the grown fixture at master 1d400d64: the walk from the sub-SELECT's values carries each seed with every end, 443,886 (seed, end) pairs for 7,000 distinct ends, which the EXISTS's hashed SubPlan does not fit in work_mem, so each outer row scans the pairs; the same walk over its ends alone answers in 331-341 ms (/tmp/carl-pdf1/pdf1-handoff.md). Acceptance: both answer on the grown fixture within the timeout, and no corpus name reads more rows than master. Depends: none. Claim: unassigned.
