---
title: "Give a quotation that recurses its definition's facts"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:58:49.606215+01:00"
---

Problem: a quotation holding `recurse` re-enters the definition it is in but lacks that definition's facts: `TYPED-VARIABLE XV [ n -- ]`, `: GT: ( n -- ) create 0 , [: recurse ;] XV ! drop ;`, `parses: GT: 1`, `: GO: ( -- ) 1 XV @ execute ; generates: GO: ( -- ^n )` is rejected at load with E-GENERATES-DECL though GO: makes a name. Acceptance: that program loads and checks; the quotation's type carries the definition's creates and parses facts; a test holds it. Depends: none. Claim: unassigned.
