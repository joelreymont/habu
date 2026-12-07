---
title: Name rows past 26 in one effect
status: open
priority: 2
issue-type: task
created-at: "2026-11-15T16:13:03.789620+01:00"
---

Problem: an effect names its rows A to Z and no more. The renderer's tables are 26 long (src/core/render.f RROW-CAP :364, RROW-KEY, RROW-LTR; RROW-NEXT :390 answers ? past Z, and RROW-LETTER :399-409 sets RROW-UNSAID and RQM), and so are the parser's (src/core/checker.f ROWMAP :6184, read by RVAR-OF :9406, TAG-VAR :10145, ROW-LEAD? :9057, which takes one upper-case letter). So a sig-less word whose effect names more rows renders no facts text and is left unrecorded with W-EFFECT-NOT-RECORDED, and its callers fail E-UNDEFINED: every quotation literal with inferred rows names two rows, so `: RQ` holding 14 `[: dup ;]` records nothing and `: RQC ( -- ) RQ` followed by 14 drops is E-UNDEFINED. The cap is Habu's own tables and the letters' count. Acceptance: an effect names every row it holds, in a spelling the renderer writes and the parser reads back that no type name can take; the tables grow; RQ records and RQC checks; RROW-CAP's and ROWMAP's 26 go. Depends: none. Claim: unassigned.
