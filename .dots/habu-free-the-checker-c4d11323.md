---
title: "Free the checker's tables when loading ends"
status: open
priority: 2
issue-type: task
created-at: "2026-12-18T09:32:30.821534+01:00"
---

Problem: a --load run keeps the checker's compile tables until it exits (CHECK:USIGS grown by doubling at src/core/checker.f:16505, 9 MB touched of 16 MB; HIDX :16873, SYMS :16927, RSYM :17018, RECORD-LINK :25649, the TFAM, TYPE-DECL, XREF and COMP tables). Measured on neubau with installed hb 3dc24169 (/tmp/carl-hbmem regions.txt): they are 30-40% of each Tender test process's peak (32 MB of entry.f's 77 MB Rss), so ~90 suites run at once hold gigabytes the programs no longer use once they stop compiling. Acceptance: a program past its last compile step holds none of those tables while it runs (secrets-start-test.f during its RUN holds about 30.7 MB of them under --memory-profile; tenderd/entry.f never calls MAIN, so it cannot show this), a program that compiles later still compiles, and the design says when the tables go and what brings them back. Depends: none. Claim: unassigned.
