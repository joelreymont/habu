---
title: Keep wide SPARQL stores within 1 MiB
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T17:40:26.483615+01:00"
---

Problem: a compile over 400 sources whose subject is `cols` of 5 columns peaks 1,179,648 to 1,245,184 for every query tried (`SELECT * WHERE { <urn:c> !<urn:q>+ ?y }` among them); 4 columns with `BIND(<urn:c> AS ?x) FILTER EXISTS { ?x !<urn:q>+ ?y }` 1,114,112; 340 sources of 6 columns 1,114,112 to 1,179,648. Cause not yet found. Acceptance: every compile of a query up to 16,384 characters over such stores maps at most 1 MiB, with an emit-test family over a wide cols store that fails before the fix. Depends: none. Claim: unassigned.
