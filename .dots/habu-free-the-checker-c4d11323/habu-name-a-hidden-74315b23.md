---
title: Name a hidden term by its family, not a copy
status: closed
priority: 2
issue-type: task
created-at: "2026-12-18T19:13:10.384235+01:00"
closed-at: "2026-12-18T19:16:48.086241+01:00"
---

Problem: HIDDEN-OF (src/core/checker.f near :7278) copies the family's name into TERM-NAMES for every hidden term it mints: st4096.f's units read 3598 bytes of TNAMEN (about 514 copies of the 7-byte name) that PARAMFAM already says. Acceptance: a hidden term's name is read through its family (PARAMFAM), TERM-NAMES holds no copy; every rendering of such a term byte-identical (the suite, Tender's and Zen's loads' output); TNAMEN's bytes on st4096.f near zero. Depends: none. Claim: agent=jerry workspace=.jj-ws.noindex/jb-mem-bufmint.
