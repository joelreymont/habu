---
title: Write SQL PostgreSQL accepts for every RV2 query
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T23:18:24.336855+01:00"
---

Problem: Habu master compiles 12 queries of the union-redesign corpus (/tmp/carl-uf9/q RV2-*, store /tmp/carl-uf9/nh-store.json) to SQL that PostgreSQL rejects on uf10: UNION types text and jsonb cannot be matched (8), jsonb = text, sparql.sameterm(jsonb, text), invalid json, and one statement timeout; an older tree wrote jsonb VALUES where master writes text. Acceptance: each compiles to SQL that runs and answers as the query means, or the store it is compiled against is shown stale and corrected. Depends: none. Claim: unassigned.
