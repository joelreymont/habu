---
title: Decide a shared effect's recordability once
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:13:02.874887+01:00"
---

Problem: REC-SIG (src/core/render.f, find by name) renders a sig-less word's inferred effect only to decide RQM, and RQ-AGAIN? keys its once-per-pass memo on the quotation's id, so each occurrence's own copy of a shared quotation is walked again (a tree walk), while RPOS-NAMED? scans the whole RPOS table per row: the accepted program `defer QQ ( a -- [ a a -- ] )` `: QU 0 QQ...QQ ;` (/tmp/qopen-probe v8; measured in /tmp/jb-print/m) takes 2.20G / 21.3G / 319G instructions at n = 12/14/16 and is rejected by the verifier's 120 s deadline (E-PROC-TIMEOUT) at n = 18. Acceptance: RPOS-NAMED? answers without scanning the table; RQ-AGAIN? keys its memo on the copy's original together with every fact of the copy that QREND reads and the original's terms do not give (each named with its reason in the memo's comment), so copies that cannot differ in RQM are walked once; v8's check grows linearly to n = 20, with a WORK-bounded test that fails on master; every verdict and message unchanged on the 9351 programs; the Zen load does not rise; the nine suites pass. Depends: none.
