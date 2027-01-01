---
title: "Give a table's memory back at the mapping limit"
status: closed
priority: 2
issue-type: task
created-at: "2027-01-01T20:52:42.909993+01:00"
closed-at: "2027-01-01T21:11:16.392724+01:00"
---

Problem: the address-cell tables unmap with the raw system call and not the munmap primitive, which gives pages back where Linux refuses to split a mapping: (MARK) in src/habu/kernel-x64.f (INDEX-BUILD, MARK-MOVE) and its arm64 twin in src/habu/habu2.f. On x86-64 a refusal there throws E-XTCELL-GROW; the arm64 path is not traced. Acceptance: both go on at the limit, by a case in test/map-limit-test.f. Depends: none. Claim: unassigned.
