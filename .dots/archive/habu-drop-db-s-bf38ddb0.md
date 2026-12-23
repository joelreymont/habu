---
title: "Drop db's fixed HOT-SLOTS bound on a transaction's pages"
status: closed
priority: 2
issue-type: task
created-at: "2026-12-21T21:26:12.514896+01:00"
closed-at: "2026-12-23T20:12:51.000000+01:00"
close-reason: "Map a transaction's spill, drop HOT-SLOTS"
---

Problem: an open db transaction keeps at most HOT-SLOTS 4096 x 512 B pages in memory; the rest spill to a file read back a page at a time: in Zen's importer pread is 16% of user cycles, 690 spill reads per item at 100k items in one transaction, cost per item rising 1.4-1.7x per tenfold transaction size (carl, /tmp/carl-gprof/out). AGENTS.md: no library fixes a count of slots. Settled design: /tmp/jerry-bugs/design-db-hotslots-result.md (option B: the spill mapped read-write and shared, the kernel's page cache as the cache; DB:HOT-SLOTS, DB:STAT-SPILL-WRITES and DB:STAT-SPILL-READS go). New public words, names approved by Joel 2026-12-21 (interview): OS-FILE:MAP-WRITE ( fd len -- nullable<u8> ), OS-FILE:RESERVE ( fd len -- n ), OS-FILE:MSYNC ( fd addr len -- n ), and, from the lane's review, OS-FILE:WRITE-BACK ( fd -- n ) (a file's changed pages written back and a failed write-back reported, without the device flush: Linux sync_file_range; ~0.2 ms against msync's ~3 ms per commit) for the spill's pre-commit sync (name approved by Joel 2026-12-22). Lean words change in lean-habu first (design section 5). Acceptance (was: design first (what bounds a transaction's memory instead, and whether db.f's words here are generated from lean-habu); then no fixed count, measured on Zen's importer. Depends: none. Claim: jerry.
