---
title: "Keep the SPARQL shapes' name map out of the store"
status: closed
priority: 2
issue-type: task
created-at: "2026-11-30T20:25:31.739482+01:00"
closed-at: "2026-11-30T21:04:08.877882+01:00"
---

Problem: src/lib/sparql/store.f PLACE-SHAPES builds the map of shape names in the store's arena, which lives through the emit, though only the read uses it. Acceptance: the map lives in the read's work arena; the store holds fewer bytes. Depends: none. Claim: unassigned.
