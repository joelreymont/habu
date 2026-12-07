---
title: Render a coded rejection for a sumtype under a typed swap
status: open
priority: 2
issue-type: task
created-at: "2026-12-07T19:30:48.841000+01:00"
---

Problem: the verifier ends with exit 89 ('render: a rejection with no code', then E-VERIFIER-ENDED) on master and with zzysroxw, for: SUMTYPE lq2<a,b> VARIANT ok a ;VARIANT VARIANT err b ;VARIANT ;SUMTYPE, then ': SAME ( a a -- a ) drop ;' and ': T ( n n -- ) LQ2:OK -rot SAME ;'. A rejection reaches render without a code. Acceptance: the cause named (which rejection site sets no code); the load and --verify-only give the same coded diagnostic for this program; a test pins it. Depends: none. Claim: unassigned.
