---
title: "Drop db's fixed HOT-SLOTS bound on a transaction's pages"
status: open
priority: 2
issue-type: task
created-at: "2026-12-21T21:26:12.514896+01:00"
---

Problem: an open db transaction keeps at most HOT-SLOTS 4096 x 512 B pages in memory; the rest spill to a file read back a page at a time: in Zen's importer pread is 16% of user cycles, 690 spill reads per item at 100k items in one transaction, cost per item rising 1.4-1.7x per tenfold transaction size (carl, /tmp/carl-gprof/out). AGENTS.md: no library fixes a count of slots. Acceptance: design first (what bounds a transaction's memory instead, and whether db.f's words here are generated from lean-habu); then no fixed count, measured on Zen's importer. Depends: none. Claim: jerry.
