---
title: Reject malformed declarations in checker callees
status: closed
priority: 3
issue-type: task
created-at: "2026-10-04T02:50:56.855112+03:00"
closed-at: "2026-12-07T18:35:05.080279+01:00"
---

Problem: dies in the pre-verifier's callees that malformed input reaches, measured by lane 553 (dot 44279554 part B): src/core/checker.f:7409 rc 70 for `DEFLINEAR n`, `DEFLINEAR ptr` or `DEFLINEAR CKLIN` twice under --verify-only (default mode: the nominal pass rejects first, unlocated, 'check.f: bad nominal type'); checker.f:6079 rc 70 for `VALUE-RECORD ckvr x nosuchtype END-VALUE-RECORD` under --verify-only; checker.f:8883 rc 76 for `s" CKX" s" ( n -- " TRUST` or `s" ( zzz -- )"` in default mode (child exits 76, check rc 69; --verify-only already gives a located E-BAD-STORED-SIGNATURE). Lines are on 09299d10+e48885d4. Fix: each is a located rejection by code through dot 44279554's statement-throw record, one record in every check.f mode, and the nominal pass's 'bad nominal type' line is located too. Acceptance: each probe seen dying first, then one located record per mode; baked: rebuild, g1 == g2, two-generation build. After: 44279554 part B.
