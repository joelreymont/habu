---
title: Read a page a transaction wrote without one call each
status: open
priority: 2
issue-type: task
created-at: "2026-12-27T10:41:39.559940+01:00"
---

Problem: a write transaction that adds many pages reads those it wrote back one at a time. Zen landing one thing with 1,000, 2,000 and 4,000 other names made too few pread64 calls to show, 78,254 and 461,121, while its write calls grew in line (36,504, 76,769, 163,478); the publishing step took 308, 688 and 1,759 ms, and DB:FIND and DB:DESCEND three times the samples for the last doubling (/tmp/carl-wave/report-othernames.md, drivers /tmp/carl-othernames/land.f and costs.f). From reading alone, not shown: pages past the mapped part of the file go through FETCHED and READ-SEALED (src/lib/db.f:1115) at every visit. Acceptance: the cause shown by a trace; a landing's page reads grow with its pages, not with visits to them, and the doubling from 2,000 to 4,000 names takes about twice the time; memory of a large transaction stays as it is. Depends: none. Claim: unassigned.
