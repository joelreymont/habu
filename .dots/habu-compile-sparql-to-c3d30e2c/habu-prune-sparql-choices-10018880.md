---
title: Prune SPARQL choices without scanning classes
status: open
priority: 2
issue-type: task
created-at: "2026-11-30T17:03:45.340391+01:00"
---

Problem: src/lib/sparql/emit.f CLASS-OF scans every class for each choice, HELD-AT a site's held classes on each lookup and SITE-SUPPORTS? every held class for each class and site; at 400 description sources PRUNE took 24% of a compile whose patterns do not fold. Acceptance: pruning grows near linearly in choices and classes, with no scan per lookup; every statement unchanged. Depends: none. Claim: unassigned.
