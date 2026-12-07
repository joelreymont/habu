---
title: "Keep a quotation input's family argument exact"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T20:15:55.432276+01:00"
---

Problem: a family argument held by value inside a quotation's input widens as if it were an output. STRUCTURE qv<a> FIELD f [ a -- ] lets QW:qv<u8> pass as QW:qv<i64>, so RUN hands -5 to a [ u8 -- ] quotation (program in /tmp/jerry-kai/famstrict-review-report.md, finding A); the direct ( [ u8 -- ] -- [ i64 -- ] ) is rejected (docs/design.md:91-94). Cause: PARAM-PAIR-SLOT (src/core/checker.f:5345) gives a slot that does not reach storage the pair's own direction, and SCH-STORE-MASK's quotation branch (src/core/type-family.f:1833-1840) does not record that the parameter sits in an input. Acceptance: that program is rejected; result<u8,n> into result<n,n> still widens; forth.md's by-value widening sentence names the exception. Depends: none. Claim: unassigned.
