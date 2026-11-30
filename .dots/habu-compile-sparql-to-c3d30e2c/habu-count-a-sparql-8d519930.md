---
title: "Count a SPARQL item's sources in one pass"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T17:10:05.449622+01:00"
closed-at: "2026-11-30T17:27:41.670788+01:00"
---

Problem: src/lib/sparql/emit.f ORIGINS collects an item's description sources with +WORK-ONCE, which scans the list for each live choice, so UNION?, ORIGIN-COUNT, JOINED-RECS and LIVE-RECS cost live choices times sources; ONE-SLOT-READS? does the same over the store's sources. Acceptance: each counts or finds sources in one pass; every statement unchanged. Depends: none. Claim: unassigned.
