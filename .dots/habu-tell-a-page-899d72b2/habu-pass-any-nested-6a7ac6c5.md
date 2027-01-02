---
title: Pass any nested table in one step
status: open
priority: 3
issue-type: task
created-at: "2027-01-02T10:00:55.232506+01:00"
---

Problem: HTML-STREAM:SEEK passes an element in one step from the four numbers SITE gives at its end, one of which names a single formatting tag the element leaves open. A table that leaves tags open in two places is read through instead, so nested ones cost the square of their depth: <table><b><i><tr><td>, <table><b><tr><i><td>, <a><table><a><tr><td> and <dl><dd><b>x, each about four times the work at twice the depth (1,500 to 3,200 million instructions at 500 levels). All are misnested, so only a page made to be slow has them deep. Acceptance: a SEEK over each of these costs the same whatever stands in the table, and GROWTH in src/lib/html-stream-test.f has them. Depends: the design of habu-tell-a-page-899d72b2, which may change what a mark left open means. Claim: unassigned.
