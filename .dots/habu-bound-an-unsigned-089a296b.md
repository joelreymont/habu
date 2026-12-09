---
title: "Bound an unsigned word's quotation input by every cell that keeps it"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T18:19:23.136942+01:00"
---

Problem: an unsigned word that stores its quotation input into two typed cells answers by store order: /tmp/jerry-join3/q/n3.f (: U dup KR ! K0 ! ;) is rejected, n4.f (stores swapped) loads, on the installed engine too. Its input shares the first store's copy of the keeper's quotation (U-BIND's CALL-VAR? branch, src/core/checker.f). Acceptance: both orders give one answer bounded by both cells; a caller handing U a rendering quotation is rejected in both orders; the join corpus is unchanged. Depends: the join feature (judge met quotations by their class). Claim: unassigned.
