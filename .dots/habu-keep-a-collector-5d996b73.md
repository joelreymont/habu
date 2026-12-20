---
title: "Keep a collector's page checks across its cutover"
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T15:59:01.277817+01:00"
---

Problem: after DB's copying collector publishes a compacted pair (Zen src/server/server.f:658 DB:START-GC-WITH), a serving process reads and checksums again pages CHECK-SHADOW (src/lib/db.f:2692) already checked through its private map: on Zen's generation store the first all-triples count after the cutover reads 112,822 pages (57.8 MB, about 410M instructions in CHECKSUM) where it read 865 before, and in 4 of the runs only about 1,077, depending on when the new pair's map is made (1 ms vs 210-250 ms after the check). Reproducer: /tmp/carl-z2rca (scripts startgc.sh, prof3.py, probe.py; neubau logs) on neubau:/tmp/carl-noprov/keep trimmed by Zen b0007988. Acceptance: the cause of both the second read and the bimodal outcome is known, and after a cutover a process checks no page twice, whichever thread makes the map. Depends: none. Claim: unassigned.
