---
title: Look a grouped sub-SELECT in a kept EXISTS up by its key
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T19:16:13.819320+01:00"
blocks:
  - habu-look-a-group-845f8e4d
---

Problem: in a kept EXISTS a sub-SELECT grouped by the variable it shares with the row is looked up per row only when its aggregates are COUNT: emit.f SELECT-ITEM gives +TABLE-READS plain = PLAIN-PATTERN?, which PLAIN-VALUE? makes false for SUM and other value-building aggregates, and ITEM-READS 0 is also what marks a table with a CTE added, so LOOKED-COLUMNS cannot tell the two apart and reads such a sub-SELECT whole for every row. Acceptance: a SUM, AVG, MIN or MAX sub-SELECT in a kept EXISTS grouped by the shared variable is joined as CROSS JOIN LATERAL (… WHERE tN.v = r.v OFFSET 0); one with a CTE added keeps its text; answers unchanged; no corpus statement reads more rows. Depends: habu-look-a-group-845f8e4d. Claim: unassigned.
