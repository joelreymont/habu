---
title: "Share a GRAPH check's probe on the branch path"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T22:26:53.216675+01:00"
blocks:
  - habu-answer-a-distinct-07678d84
---

Problem: once a FROM item's constant leaves share one EXISTS probe (dot 07678d84), the GRAPH check in src/lib/sparql/emit-test.f still writes two: with no aggregate FLAT does not pool F, so the branch path writes the leaves' FROMs as (..t.r..) AS t1 and AS t2, which ONE-FROM? does not match. Acceptance: the GRAPH check writes one probe; answers unchanged; no corpus statement slower. Depends: 07678d84. Claim: unassigned.
