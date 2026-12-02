---
title: "Hold a SPARQL source union's state once"
status: open
priority: 2
issue-type: task
created-at: "2026-12-01T20:50:37.722088+01:00"
---

Problem: a source union's item, kept branches and table are held twice, in relation and item (src/lib/sparql/emit-plan.f), and passed as a pair to BRANCH-COUNT, MADE?, FLAT-COUNT, BRANCHES-OF, ANY-OF, WRITE-UNION and BY-BRANCH?. Acceptance: one place holds them and those words take it; the random corpus's statements equal and no store's summed or largest compile peak rises (a single compile's peak moves by a chunk either way when record sizes change the arena's packing). Depends: none.
