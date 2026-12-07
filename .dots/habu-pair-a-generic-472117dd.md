---
title: "Pair a generic call's family as its direct form"
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T23:47:08.311381+01:00"
---

Problem: a generic word whose type argument is a family answers otherwise than the same word written for that type. With `STRUCTURE by<a> FIELD x a ;STRUCTURE` and `GF ( by<a> a -- a )`, `by<by<u8>> by<i64>` into `by<i64>` is rejected, where the direct form accepts it. With `STRUCTURE qo<a> FIELD q [ -- a ] ;STRUCTURE` and `HF ( qo<a> qo<a> -- qo<a> )`, `qo<by<u8>> qo<by<i64>>` into `qo<by<i64>>` is accepted, where the direct form rejects it. The cause is not known. Acceptance: the cause is named; the generic and the direct form give one answer for both programs and for the same two with a plain type argument (u8 and i64) in the family's place, or docs/forth.md states the rule by which they differ; the two programs are cases in test/ptr-elem-test.f. Depends: none. Claim: unassigned.
