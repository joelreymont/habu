---
title: Name rows past 26 in one effect
status: open
priority: 2
issue-type: task
created-at: "2026-11-15T16:13:03.789620+01:00"
---

Problem: an effect names its rows A to Z and no more. The renderer's tables are 26 long (src/core/render.f RROW-CAP :364, RROW-KEY, RROW-LTR; RROW-NEXT answers ? past Z, setting RROW-UNSAID and RQM), and so are the parser's (src/core/checker.f ROWMAP :6184, SG-ROWS and SG-ROWS-LET :6688-6689, read by RVAR-OF :9406, TAG-VAR :10145, ROW-LEAD? :9057, which takes one upper-case letter). So a sig-less word whose effect names more rows renders no facts text and is left unrecorded with W-EFFECT-NOT-RECORDED: `: RW` calling CODE-RECLAIM:INVALIDATE! 14 times records nothing, and a caller such as `: RCALL ( -- ) [: drop ;]` 14 times then RW finds no effect for it; every quotation literal with inferred rows names two rows, so 14 `[: dup ;]` literals in one sig-less word reach it. The cap is Habu's own tables and the letters' count. Acceptance: an effect names every row it holds, in a spelling the renderer writes and the parser reads back that no type name can take; the tables grow; the RW/RCALL pair loads and RCALL checks; RROW-CAP's and ROWMAP's 26 go. Depends: none. Claim: unassigned.
