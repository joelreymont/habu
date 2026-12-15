---
title: Open a held quotation chain without copying each occurrence
status: open
priority: 2
issue-type: task
created-at: "2026-12-15T09:13:02.857852+01:00"
---

Problem: Q-OPEN (src/core/checker.f near :8593) makes "copies of the origin's rows, one level" each time Q>DIN of a held quotation is read, giving each nested occurrence its own new quotation, so a reader that opens each held quotation it passes turns a shared quotation chain into an exponential tree. The shape walks read stored rows instead (stage 1); the identity readers, which need a copy's own terms, still open: NO-SCOPE?* (:4692), KEEP-QUOTS* (:4838) and KEEP-INNER* (:4880). With `defer QQ ( a -- [ a a -- ] )` and n QQ, these accepted programs stay exponential in n: v1 `defer QBOX ( a -- ^a )` `: QV ( -- ) 0 QQ...QQ dup QBOX ! ;` through NO-SCOPE?* (peak memory 24, 52, 163 MB at n=12, 14, 16), and v8 `: QU 0 QQ...QQ ;` through KEEP-QUOTS* and KEEP-INNER* (0.16, 0.85, 11.2 s at n=12, 14, 16); v7 `: QL ( -- ) [: 0 QQ...QQ ;] drop ;` checks in constant memory since stage 1, test/signature-nesting.f bounding it. `defer SAME ( a a -- a )` `: QG ( b -- b ) 0 QQ...QQ SAME [: ( b -- ) drop ;] drop ;`, which is rejected, peaks at 50, 182, 690 MB at n=12, 14, 16 through KEEP-QUOTS*. A legal program exhausts memory. Related to the paused copy redesigns (habu-check-two-different-0674c57c) but a bug: exponential memory. Acceptance: the chain's check grows linearly in n in time and memory, with a test that fails on master; every verdict and message unchanged on the 9351 programs; the Zen load does not rise; the nine suites pass. Depends: none.

Paused (stage 2, the deferred-mark redesign of identity readers): Joel's interview answer 2026-12-15 kept it paused with the copy redesigns.

Also: the rejected program /tmp/jb-ptrstamp/rep/rq*.f takes 0.80G / 1.06G / 1.87G / 5.11G instructions at n = 12/16/18/20 (/tmp/jb-print/m), with CHECKER-QUOT-FRESH:RENEW* 35.5%, TFAM-PAIR-SLOT 17% and SCOPED-TYPE?* 9% sampled at n = 18 and rendering under 1%; whether its cause is this dot's must be shown, else it gets its own dot.

Also required: v8 (`: QU 0 QQ...QQ ;`) checks in time linear in n up to n = 20 (today 0.92G/1.40G/3.31G/11.0G/42.0G at n = 12..20 after the rendering fix); its record build's E-COPY* and its body check's RENEW* copy each occurrence.

The record build (PUBLISH-BODY > E-BUILD-AS > E-COPY*) needs each copy's own facts, cap and flows (EN.E, EN.F, E-FLOWS-SAVE start from each numbered term's own FLOW-HEAD), so it is a stage-2 identity reader; and under SAVE-KEPT every quotation place gets its own number (E-QUOT-NUM, keyed by term identity), so v8's saved record has 2^n - 1 quotation places: a linear v8 also needs one number per term, a saved-format change.

Also from per-place numbering: SITES, run by a call's E-AK-LIST over the callee's instance rows, takes 1,798 and 7,174 calls at n = 8 and 10 for `defer RG-ONE ( -- fresh-region-a )` `: QF RG-ONE 0 QQ...QQ ;` `: QC ( -- ) QF 2drop ;` with no copy opened, as QF's saved record gives each quotation place its own term, so the rows it walks are a tree of 2^n quotations; SITES stamps each quotation it finishes, so a record of one term per quotation makes it linear.

Also: t1 (`defer RV-SP2 ( a -- ^rvsp<a,a> )` `: T1 0 QQ...QQ RV-SP2 drop ;`) still grows 2^n through unification: NO-SCOPE-PAIR? > NO-SCOPE?* opens the shared chain once per route (81% inclusive at n = 16, Q-OPENED 72%, RENEW* 53%; 82M / 260M / 971M instructions at n = 12 / 14 / 16 after the cast walks visit each quotation once, 19f8bba9), the stage-2 identity reader.
