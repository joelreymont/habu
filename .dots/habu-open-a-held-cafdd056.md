---
title: Open a held quotation chain without copying each occurrence
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:13:02.857852+01:00"
---

Problem: Q-OPEN (src/core/checker.f near :8597) makes "copies of the origin's rows, one level" each time Q>DIN of a held quotation is read, giving each nested occurrence its own new quotation, so a shared quotation chain becomes an exponential tree: `defer QQ ( a -- [ a a -- ] )` then `: QG ( b -- b ) 0 QQ...QQ SAME [: ( b -- ) drop ;] drop ;` (n QQ) makes PTR-RECORD-RESTRICT* 105, 1,785, 7,161, 28,665 calls at n=4, 8, 10, 12, and peak memory 50, 182, 690 MB at n=12, 14, 16 (16 MB without the `( b -- )` declaration); a profile at n=16 has RENEW* at 58% (/tmp/jb-ptrstamp: rep/qqN.f, qq16.perfdata). A legal program exhausts memory. Related to the paused copy redesigns (habu-check-two-different-0674c57c) but a bug: exponential memory. Acceptance: the chain's check grows linearly in n in time and memory, with a test that fails on master; every verdict and message unchanged on the 9351 programs; the Zen load does not rise; the nine suites pass. Depends: none.

Paused (stage 2, the deferred-mark redesign of identity readers): Joel's interview answer 2026-12-15 kept it paused with the copy redesigns; stage 1 (shape walks reading stored rows) proceeds.

Also: the rejected program /tmp/jb-ptrstamp/rep/rq*.f takes 0.80G / 1.06G / 1.87G / 5.11G instructions at n = 12/16/18/20 (/tmp/jb-print/m), with CHECKER-QUOT-FRESH:RENEW* 35.5%, TFAM-PAIR-SLOT 17% and SCOPED-TYPE?* 9% sampled at n = 18 and rendering under 1%; whether its cause is this dot's must be shown, else it gets its own dot.
