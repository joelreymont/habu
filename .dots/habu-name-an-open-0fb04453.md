---
title: "Name an open width's variable as the source does"
status: open
priority: 2
issue-type: task
created-at: "2026-12-09T01:13:44.687414+01:00"
---

Problem: `SUMTYPE box<a> VARIANT make a ;VARIANT ;SUMTYPE  : K ( ^box<a> a -- ^box<a> a ) ;  defer D ( -- )  : L K swap @ drop is D ;` is E-MISMATCH 'variant `make` holds `b`', help 'give `b` a concrete type', though nothing in the source is named b; the record read before the rejection's pin names it a. The cause is not known (/tmp/jerry-pin/q a.f, j.f, k.f show the same). Acceptance: the cause is found, and each variable a rejection names is named as the signature that declares it, or as the record's other text names it. Depends: none. Claim: unassigned.
