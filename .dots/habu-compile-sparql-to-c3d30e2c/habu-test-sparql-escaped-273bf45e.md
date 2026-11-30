---
title: Test SPARQL escaped terms and repeated names
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T20:25:31.760293+01:00"
---

Problem: no store test reads an accepted escape, so a term text written through WRITTEN-TERM$ differing from PLAIN-TERM$'s would pass; no test rejects a repeated key set name or shape name. Acceptance: store-test reads one term written with and without an escape to the same text, and rejects each repeated name at its second place. Depends: none. Claim: unassigned.
