---
title: "Ask the disk for a scan's next pages together"
status: open
priority: 2
issue-type: task
created-at: "2026-12-24T06:40:40.054187+01:00"
---

Problem: READ-SEALED (src/lib/db.f:1112) reads each page's first 512 bytes with its own pread, so the kernel reads no further ahead: a cold Tender query waited 92,662 times, 11 s on spark at 0.12 ms each, ~130 s at prod1's 3.1 ms; 27 of 30 queries pass 5 s from a cold disk, none from memory (carl /tmp/carl-jerry-1224.md item 2; /tmp/norbert-warm-store.md). Acceptance: a range scan asks the disk for the pages its branch names together before reading them one by one (posix_fadvise WILLNEED or readahead over the branch's children), with nothing added where the pages are in memory; the cold queries measured before and after. Depends: none. Claim: unassigned.
