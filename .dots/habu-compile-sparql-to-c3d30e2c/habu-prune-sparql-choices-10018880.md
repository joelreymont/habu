---
title: Prune SPARQL choices without scanning classes
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T17:03:45.340391+01:00"
closed-at: "2026-11-30T19:06:50.870167+01:00"
---

Problem: src/lib/sparql/emit.f SWEEP looks each live class of a site up at every other site of its domain (SUPPORTED?, SITE-SUPPORTS?: a binary search by HELD-AT, then a scan of the site's held when the class is not live there); at 400 description sources, 5 patterns that do not fold, PRUNE is 11.4% of the compile and HELD-AT 5.9%. Acceptance: a sweep costs time linear in its domain's held classes, apart from the classes some site lacks; every statement unchanged. Depends: none. Claim: unassigned.
