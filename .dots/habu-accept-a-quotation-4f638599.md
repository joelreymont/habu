---
title: Accept a quotation that only moves an open value
status: open
priority: 2
issue-type: task
created-at: "2026-12-04T16:28:02.932195+01:00"
---

Problem: `50 OPTION:NONE 3 [: swap ;] execute {: k:n o:option<str> :}` is rejected with E-LINEAR-COPY ("may copy a linear value") on public hb and the width candidate; with a closed value it is accepted. The reviewer's reading: the quotation's UNSIZED moved variable meets a layout that may be linear and ONE-CELL-MET reports MD-MOVED-LINEAR (src/core/checker.f), though the quotation only moves the value; cause unproven. Acceptance: the program is accepted and leaves 50 3; a quotation that copies such a value is still rejected; a test holds both. Depends: none. Claim: unassigned.
