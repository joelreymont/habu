---
title: Answer a distinct predicate list by probes
status: open
priority: 2
issue-type: task
created-at: "2026-12-08T20:12:00.789967+01:00"
blocks:
  - habu-measure-zen-reads-28789520
---

Problem: Zen corpus zq-sap:156, SELECT DISTINCT ?p WHERE { ?s ?p ?o } ORDER BY ?p, answers base sap in 60 ms on carl_load36, but on a base stored late in knowledge.quad (base 125) its presence probes seq-scan quad for the base's first row, 2.9 s; whether the index Zen's schema has for a base's statements answers them is not measured, since the fixture lacks it. Acceptance: on a fixture at Zen's schema, zq-sap:156 under 100 ms on sap and on a base stored late, with the same document; no Zen corpus query slower. Depends: habu-measure-zen-reads-28789520.
