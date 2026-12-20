---
title: Check each page once on a writer handle
status: open
priority: 2
issue-type: task
created-at: "2026-12-20T16:17:28.022800+01:00"
---

Problem: a writer handle reads without a map (src/lib/db.f READ-PAGE and BODY-PAGE fall back to READ-SEALED: pread plus CHECKSUM), so every page a write transaction reads is read and checksummed again, however often the process has checked it: Zen's index-name trim at start made 5,970,674 sealed reads on a 385k-page store, and one collection reads the old pair three times (ESTIMATE 149,626 through the database map, then VERIFY-NODE and COPY-TREE 178,773 each on the writer handle). Evidence: /tmp/carl-reread/summary.txt, neubau-summary.txt, logs. Acceptance: a committed page is read and checked at most once per process, whichever handle reads it. Depends: none. Claim: unassigned.
