---
title: Keep what a joined quotation does
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T10:30:46.939457+01:00"
---

Problem: a then join of two quotations whose results differ in facts loses the facts of one result, so a program stores a parsing or rendering quotation into a TYPED-VARIABLE of [ -- ], and the answer depends on the arms' order. /tmp/jerry-dord9/p/u5.f (`TYPED-VARIABLE KV [ -- ]  : S ( bool -- ) [: ;] swap if [: dup KV ! ;] else [: KV ! [: parse-name drop ;] ;] then execute KV ! ;`) loads; u6.f, the same with the arms swapped, is rejected E-MISMATCH; u2.f and u1.f likewise with a rendering quotation. Acceptance: u2 and u5 are rejected as u1 and u6 are; a test holds both orders. Depends: none. Claim: unassigned.
