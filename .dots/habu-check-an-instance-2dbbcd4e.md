---
title: "Check an instance's argument count against its family"
status: open
priority: 2
issue-type: task
created-at: "2026-12-10T21:06:58.689847+01:00"
---

Problem: src/core/type-family.f TFAM-INST-LIN-N's owned-cells walk and TFAM-INST-WIDTH@ read argument frame cells by the family's parameter count; a term with fewer arguments than its family has parameters makes them read cells nobody wrote (the deleted TFC path read stale TFC-VARS the same way); a stale cell holding the owns walk's -1 - node marker would make it index cell -1 of the TFW array, an out-of-bounds read and write. Acceptance: either the checker shows no checked program can make such a term (and the walk says why), or such a term is rejected where it is made; no frame cell is read unwritten. Depends: none. Claim: unassigned.
