---
title: Answer pd4-F2 and pd4-F2p on the grown corpus fixture
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T15:37:21.384372+01:00"
---

Problem: test/sparql/corpus/pd4-F2.rq and pd4-F2p.rq (BIND(EXISTS { a sub-SELECT, then ?m <urn:b>* ?z or + ?z, FILTER(?z = ?o) } AS ?t)) time out at the corpus measure's 20 s statement_timeout on the grown fixture at master 1d400d64; cause not found. Acceptance: both answer on the grown fixture within the timeout, and no corpus name reads more rows than master. Depends: none. Claim: unassigned.
