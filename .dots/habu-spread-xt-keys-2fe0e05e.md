---
title: "Keep one xt table slot per xt"
status: open
priority: 2
issue-type: task
created-at: "2026-12-17T07:35:48.425370+01:00"
---

Problem: XREF:ENTRY-PUT (src/coreProblem: XREF's xt table (src/core/checker.f ENTRY-SLOT, ENTRY-PUT, ENTRY-BUILD, ENTRY-REC) puts every record under its xt, so aliases sharing an xt (1459 xts carry 2329 extra records on the Zen load, up to 152 on the TYPE-WORD body) form one run each insert walks: 313249 probe iterations for 107339 puts, about 110K of them from duplicates, and where those long runs land follows code layout (295K to 329K across xt shifts of 0 to 64 bytes); key spread and stale slots are not the cause (census /tmp/jb-xtspread, master af176e46). Acceptance: the table holds one slot per xt naming its oldest live record, an insert reuses a stale slot only after looking past it for a matching xt, ENTRY-REC answers the oldest named record below top as today (scanning records upward from the oldest at that xt when that one is unnamed); the Zen load's probe iterations about 197K and within noise across placement-only builds; the 9351 programs identical. Depends: none.
