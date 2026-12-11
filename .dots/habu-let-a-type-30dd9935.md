---
title: Let a type-variable join leave quotation blocks apart
status: open
priority: 2
issue-type: task
created-at: "2026-12-11T09:32:25.316589+01:00"
---

Problem: : SAME ( a a -- a ) drop ; ... [: x drop ;] c SAME drop is rejected E-LOCAL-ESCAPE today: SAME's two inputs meet through one type variable (a QK-JOIN pair under UK-CALL), which binds their quotation blocks into one, the same over-rejection as a branch join (dot habu-let-a-direct-dc596479; design /tmp/jerry-bugs/blocks-design-result.md). Acceptance: once a branch join leaves blocks apart, this pair kind does too after its flow direction is confirmed; the program loads; every program rejected for a real escape stays rejected. Depends: habu-let-a-direct-dc596479. Claim: unassigned.
