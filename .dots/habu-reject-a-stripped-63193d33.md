---
title: Reject a stripped program that stores into a dictionary record
status: open
priority: 2
issue-type: task
created-at: "2026-12-16T14:41:35.673773+01:00"
---

Problem: a stripped program (no dictionary records: DBASE = CP, NDICT 0, alias delta 0; arm64 boot.f, boot-x64.f) that reaches a word storing into a record is no longer rejected at link time when the store goes through the region's write alias: XREF:FLAG-SET (so XREF:SEAL, MARK-COPY, MARK-UNITS, seal-package) since 23935cb4, WL-STAMP (src/core/checker.f, XREF:RETIRE and REVIVE) and imm-mark/immediate (src/habu/habu2.f) before it; the store then faults, lands in the unmapped gap, or silently ORs a bit into the program's own data. UNSAFE-NAME? (src/habu/link-band.f) keys only on listed kernel primitives reached outside the build's own records (record writers listed today: wide-mark, record-facts!, xref-retarget, ndict!). Acceptance: every path that stores into a record is rejected for a stripped program at link time with E-CANNOT-RUN-STRIPPED, by a means that does not extend habu1.f/habu2.f machinery (docs/design.md 'Machinery being replaced') unless nothing else will do, with a link-place test where : MAIN ( -- ) 0 XREF-REC XREF:SEAL ; is rejected. Depends: none.
