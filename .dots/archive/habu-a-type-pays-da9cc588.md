---
title: A type pays for others of its name
status: closed
priority: 2
issue-type: task
created-at: "2027-01-02T15:20:56.324546+01:00"
closed-at: "2027-01-02T15:20:56.339118+01:00"
---

Problem: TFX in src/core/type-family.f chains families by tail alone, so a package's ENUM result walks every package's result, and TDECL-VAR-TAKEN? in src/core/sumtype.f scans every variant at each SUMTYPE and DEFTYPE. Acceptance: in test/checker-growth-test.f the next of many same-named types, and a SUMTYPE after many variants, costs what the first did. Depends: none. Claim: unassigned.
