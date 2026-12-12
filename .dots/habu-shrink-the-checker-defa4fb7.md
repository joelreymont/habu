---
title: "Shrink the checker's per-word tables to what is read"
status: open
priority: 2
issue-type: task
created-at: "2026-12-13T00:19:21.510133+01:00"
---

Problem (tenderd, 77 MB peak): USIGS records' 72-byte headers are 46% of the store, with ER.CTL, ER.NONZERO and ER.PASS (src/core/checker.f:15966) zero in all 60,790 records and ER.ACTIVE always 1; NORET holds 85,092 64-byte entries for 55,649 symbols, 29,443 (35%) superseded by the very next entry (CHECK check-walk.f:1902 then STORE checker.f:24914 for the same symbol), its CREATES, SOURCE, NONZERO and READS fields non-zero in under 1%; HIDX maps 8 tables of 65,536 slots for a few thousand entries. Measured on Zen, tender and tenderd loads, master 251f97cc (/tmp/jb-real2/out). Acceptance: each table holds only what a later step reads (fields always zero dropped or stored apart, a superseded NORET entry replaced, HIDX sized to its entries); peak memory of the three loads falls accordingly; any saved format changed by hard cutover; every verdict and message unchanged on the 9351 programs; warm equals cold; the nine suites pass. Depends: none.
